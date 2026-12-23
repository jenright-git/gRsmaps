#' Map the concentrations of an analyte
#'
#' Colours each location by its highest result for one analyte in a monitoring
#' round. The result is the one [gRs::min_max_locations()] reports: the highest
#' detection, or the highest limit of reporting where nothing was detected.
#' Non-detects are drawn hollow.
#'
#' Total and dissolved results are never pooled. [gRs::data_processor()] names
#' filtered results `"Dissolved ..."`, so each is mapped as its own analyte.
#' Where a table holds dissolved results and any others under one name, filter
#' `fraction` first. Results with and without a unit are not pooled either.
#'
#' @inheritParams map_locations
#' @param data chemistry tibble from [gRs::data_processor()].
#' @param filter_analyte the `chem_name` to map. Only needed where `data`
#'   holds more than one.
#' @param round_col name of the column naming the monitoring round. Can be
#'   given with or without quotes. By default the first of `monitoring_round`,
#'   `task_code`, `date` or `sampled_date_time` that `data` carries.
#' @param round the round to map. Default `NULL`, the latest round present.
#' @param breaks concentrations to split the colour classes at, e.g. a
#'   guideline value. A class includes its upper break. Default `NULL` splits
#'   the detections at their quartiles.
#' @param colours optional colours for the classes. Any of:
#'   * the name of a palette in [grDevices::hcl.pals()] or
#'     [grDevices::palette.pals()], e.g. `"YlOrRd"`. Its darker end marks the
#'     higher results.
#'   * a vector of two or more hex codes or colour names, from low to high,
#'     blended to suit the number of classes.
#'   * a vector named by class as the legend shows it, e.g.
#'     `c("Non-detect" = "grey80")`, to set only some.
#' @param radius point radius in pixels. Give two, e.g. `c(5, 18)`, to size the
#'   points from the lowest detection to the highest. Non-detects are drawn at
#'   the smaller size, whatever their limit of reporting. The size legend can be
#'   dragged off any points it covers.
#' @param continuous colour the detections on a continuous scale, rather than in
#'   classes. Default `FALSE`. Classes are still used where there are fewer than
#'   two different detections to scale between.
#' @param log_scale space a continuous colour scale and point sizes by the
#'   logarithm of the concentration, so one high result does not hide the
#'   differences between the rest. Default `TRUE`.
#' @param show_no_results also show the locations in `data` with no result for
#'   the analyte in the round, as grey points. They are drawn at the smaller size
#'   where `radius` gives two. Default `FALSE` leaves them off the map.
#'
#' @inherit map_locations return
#' @export
#'
#' @examples
#' map_concentrations(gRs::gRs_data, filter_analyte = "Phosphorus")
#'
#' map_concentrations(
#'   gRs::gRs_data,
#'   filter_analyte = "Phosphorus",
#'   round = "2023-05",
#'   breaks = c(0.01, 0.025),
#'   colours = "YlOrRd"
#' )
#'
#' # sized and coloured by concentration
#' map_concentrations(
#'   gRs::gRs_data,
#'   filter_analyte = "Phosphorus",
#'   radius = c(5, 18),
#'   continuous = TRUE
#' )
#'
#' # LOC_01 was not sampled in the latest round
#' gRs::gRs_data |>
#'   dplyr::filter(location_code != "LOC_01" | monitoring_round != "2024-02") |>
#'   map_concentrations(filter_analyte = "Phosphorus", show_no_results = TRUE)
map_concentrations <- function(
  data,
  filter_analyte = NULL,
  round_col = NULL,
  round = NULL,
  breaks = NULL,
  coords = NULL,
  crs = NULL,
  labels = TRUE,
  radius = 9,
  style = NULL,
  colours = NULL,
  continuous = FALSE,
  log_scale = TRUE,
  show_no_results = FALSE,
  ...
) {
  check_map_options(...)
  check_columns(data, CHEMISTRY_COLUMNS)
  check_breaks(breaks, continuous)
  all_data <- with_text_codes(data)
  data <- filter_one_analyte(all_data, filter_analyte)
  measured <- dplyr::filter(data, !is.na(.data$concentration))
  unit <- one_unit(measured)
  fraction <- one_fraction(measured)

  highest <- max_by_location(data, {{ round_col }}, round)
  draw_concentrations(
    dplyr::mutate(highest, .step = 1L),
    data = data,
    all_data = all_data,
    unit = unit,
    subtitle = c(fraction, round_label(highest)),
    breaks = breaks,
    coords = coords,
    crs = crs,
    radius = radius,
    colours = colours,
    continuous = continuous,
    log_scale = log_scale,
    show_no_results = show_no_results,
    labels = labels,
    style = style,
    ...
  )
}

#' @noRd
check_breaks <- function(breaks, continuous, call = rlang::caller_env()) {
  if (continuous && !is.null(breaks)) {
    cli::cli_abort(
      "{.arg breaks} splits the results into classes, so it cannot be used with
       {.code continuous = TRUE}.",
      call = call
    )
  }
}

#' Draw the highest results of one round or more, on one scale
#'
#' @param highest results from `max_by_location()`, with the `.step` of the
#'   round each belongs to
#' @param data,all_data the analyte's results, and those of every analyte
#' @param subtitle parts of the legend subtitle
#' @param steps the `.step` of each round, and the `.round` to name in popups
#' @param ... further arguments to `draw_points()`
#' @noRd
draw_concentrations <- function(
  highest,
  data,
  all_data,
  unit,
  subtitle,
  breaks,
  coords,
  crs,
  radius,
  colours,
  continuous,
  log_scale,
  show_no_results,
  steps = dplyr::tibble(.step = 1L, .round = NA_character_),
  ...,
  call = rlang::caller_env()
) {
  highest <- highest |>
    dplyr::arrange(dplyr::desc(.data$concentration)) |>
    dplyr::distinct(.data$location_code, .data$.step, .keep_all = TRUE)
  rounds <- steps$.round[match(highest$.step, steps$.step)]
  subtitles <- \(...) paste(c(subtitle, ...), collapse = ", ")

  detected <- highest$detect_flag %in% "Y"
  continuous <- continuous &&
    dplyr::n_distinct(highest$concentration[detected]) > 1
  sized <- is.numeric(radius) && length(radius) == 2
  classes <- concentration_classes(
    highest$concentration,
    detected,
    if (continuous) numeric() else breaks
  )
  results <- format_result(highest)
  fractions <- fraction_names(highest)

  points <- highest |>
    dplyr::transmute(
      .data$location_code,
      .data$.step,
      .data$concentration,
      .class = as.character(classes),
      .tooltip = paste0(.data$location_code, ": ", results),
      .popup = purrr::map_chr(seq_along(results), \(i) {
        popup_html(
          .data$location_code[[i]],
          popup_rows(c(
            "Analyte" = .env$data$chem_name[[1]],
            "Round" = .env$rounds[[i]],
            "Highest result" = results[[i]],
            "Fraction" = fractions[[i]],
            "Sampled" = pluck_text(highest, "date", i),
            "Sample" = pluck_text(highest, "field_id", i)
          ))
        )
      })
    )

  title <- paste0(data$chem_name[[1]], " (", unit, ")")
  aesthetics <- list(radius = radius)
  if (continuous || sized) {
    scale <- concentration_scale(
      highest$concentration,
      detected,
      log_scale,
      call = call
    )
    points$.value <- scale$value
  }
  if (sized) {
    points$.size <- dplyr::coalesce(scale$value, scale$limits[[1]])
    aesthetics <- size_aesthetics(scale$limits, sort(radius))
  }
  if (continuous) {
    ramp <- concentration_ramp(colours, 5, call = call)
    unscaled <- c(
      rlang::set_names(HOLLOW_COLOUR, NON_DETECT),
      if (show_no_results) rlang::set_names(NO_RESULTS_COLOUR, NO_RESULTS)
    )
    if (is_named(colours)) {
      unscaled <- replace_colours(unscaled, colours, call = call)
    }
    aesthetics <- c(
      aesthetics,
      colour_aesthetics(scale$limits, ramp, unscaled)
    )
    palette <- c(unscaled, "Detected" = ramp[[length(ramp)]])
  } else {
    palette <- concentration_palette(
      c(levels(classes), if (show_no_results) NO_RESULTS),
      colours,
      call = call
    )
  }

  if (show_no_results) {
    locations <- location_points(all_data, coords = coords, crs = crs)
    points <- locations |>
      dplyr::inner_join(
        tidyr::expand_grid(location_code = locations$location_code, steps),
        by = "location_code"
      ) |>
      dplyr::left_join(points, by = c("location_code", ".step")) |>
      fill_no_results(smallest = if (sized) scale$limits[[1]])
  } else {
    points <- location_points(highest, coords = coords %||% data, crs = crs) |>
      dplyr::inner_join(points, by = "location_code")
  }
  map <- rlang::inject(draw_points(
    points,
    palette = palette,
    hollow = NON_DETECT,
    legend_title = if (!continuous) title,
    legend_subtitle = subtitles(),
    !!!aesthetics,
    ...,
    call = call
  ))

  if (continuous) {
    map <- map |>
      add_colour_legend(
        scale,
        ramp,
        title = legend_heading(
          title,
          subtitles(if (log_scale) "log scale")
        ),
        unscaled = unscaled[names(unscaled) %in% points$.class]
      )
  }
  if (sized) {
    map <- add_size_legend(map, scale, sort(radius), unit, log_scale)
  }
  map
}

#' Put detections on the scale colours and sizes are interpolated along
#' @returns a list of `value`, `NA` for non-detects; its `limits`; and the
#'   positions `at` which to label the legend, with their `labels`
#' @noRd
concentration_scale <- function(
  concentration,
  detected,
  log_scale = TRUE,
  call = rlang::caller_env()
) {
  value <- dplyr::if_else(detected, concentration, NA_real_)
  if (log_scale) {
    if (any(value <= 0, na.rm = TRUE)) {
      cli::cli_abort(
        c(
          "Results of zero or less have no place on a log scale.",
          "i" = "Set {.code log_scale = FALSE}."
        ),
        call = call
      )
    }
    value <- log10(value)
  }
  if (all(is.na(value))) {
    return(list(
      value = value, limits = c(0, 1), at = numeric(), labels = character()
    ))
  }

  limits <- range(value, na.rm = TRUE)
  at <- unique(seq(limits[[1]], limits[[2]], length.out = 3))
  # Interpolation needs two different limits.
  if (length(at) == 1) {
    limits[[1]] <- limits[[2]] - 1
  }
  list(
    value = value,
    limits = limits,
    at = at,
    labels = format_number(if (log_scale) 10^at else at)
  )
}

#' Radius by concentration, with labels kept clear of the larger points
#' @noRd
size_aesthetics <- function(limits, radius) {
  list(
    radius = mapgl::interpolate(".size", values = limits, stops = radius),
    label_offset = mapgl::interpolate(
      ".size",
      values = limits,
      stops = (radius + 3) / 11
    )
  )
}

#' Colour by concentration
#' @param unscaled colours of the non-detects and, optionally, "No results"
#' @noRd
colour_aesthetics <- function(limits, ramp, unscaled) {
  values <- seq(limits[[1]], limits[[2]], length.out = length(ramp))
  aesthetics <- list(
    colour = mapgl::interpolate(
      ".value",
      values = values,
      stops = ramp,
      na_color = unscaled[[NON_DETECT]]
    ),
    stroke = mapgl::interpolate(
      ".value",
      values = values,
      stops = stroke_colour(ramp),
      na_color = "#666666"
    )
  )
  if (!NO_RESULTS %in% names(unscaled)) {
    return(aesthetics)
  }

  # Neither has a value, so they are told apart by class.
  grey <- unscaled[[NO_RESULTS]]
  absent <- list("==", mapgl::get_column(".class"), NO_RESULTS)
  list(
    colour = list("case", absent, grey, aesthetics$colour),
    stroke = list("case", absent, stroke_colour(grey), aesthetics$stroke)
  )
}

#' @param unscaled named colours of the points that are off the scale
#' @noRd
add_colour_legend <- function(map, scale, ramp, title, unscaled) {
  swatches <- paste0(
    "<br><small><span style='display:inline-block;width:10px;height:10px;",
    "border:1px solid #666666;border-radius:50%;background:", unscaled,
    "'></span> ", names(unscaled), "</small>",
    recycle0 = TRUE
  )
  title <- paste(c(title, swatches), collapse = "")
  mapgl::add_continuous_legend(
    map,
    legend_title = title,
    values = scale$labels,
    colors = unname(ramp),
    position = "top-left",
    draggable = TRUE,
    style = legend_look()
  )
}

#' @noRd
add_size_legend <- function(map, scale, radius, unit, log_scale) {
  if (length(scale$at) == 0) {
    return(map)
  }
  mapgl::add_categorical_legend(
    map,
    legend_title = legend_heading("Point size", if (log_scale) "log scale"),
    values = htmltools::htmlEscape(paste(scale$labels, unit)),
    colors = rep("#4d4d4d", length(scale$at)),
    patch_shape = "circle",
    sizes = 2 * stats::approx(scale$limits, radius, scale$at)$y,
    position = "bottom-right",
    margin_bottom = 35,
    draggable = TRUE,
    style = legend_look(),
    add = TRUE
  )
}

NON_DETECT <- "Non-detect"
NO_RESULTS <- "No results"

#' Describe the locations that were joined to no result
#' @param smallest the `.size` to give them, where points are sized
#' @noRd
fill_no_results <- function(points, smallest = NULL) {
  points <- points |>
    dplyr::mutate(
      .tooltip = dplyr::coalesce(
        .data$.tooltip,
        paste0(.data$location_code, ": ", NO_RESULTS)
      ),
      .popup = dplyr::coalesce(
        .data$.popup,
        purrr::map2_chr(.data$location_code, .data$.round, \(x, round) {
          popup_html(x, popup_rows(c("Round" = round)), subtitle = NO_RESULTS)
        })
      ),
      .class = dplyr::coalesce(.data$.class, NO_RESULTS)
    )
  if (!is.null(smallest)) {
    points$.size <- dplyr::coalesce(points$.size, smallest)
  }
  points
}

#' Class each concentration for colouring
#' @returns a factor, non-detects first
#' @noRd
concentration_classes <- function(concentration, detected, breaks = NULL) {
  if (is.null(breaks)) {
    breaks <- concentration[detected] |>
      stats::quantile(c(0.25, 0.5, 0.75), na.rm = TRUE, names = FALSE) |>
      signif(2)
  }
  breaks <- sort(unique(breaks))

  if (length(breaks) == 0) {
    bands <- rep("Detected", length(concentration))
    names <- "Detected"
  } else {
    text <- format_number(breaks, digits = 7)
    names <- c(
      paste("\u2264", text[[1]]),
      if (length(text) > 1) {
        paste(">", text[-length(text)], "to", text[-1])
      },
      paste(">", text[[length(text)]])
    )
    bands <- names[findInterval(concentration, breaks, left.open = TRUE) + 1]
  }

  factor(
    dplyr::if_else(detected, bands, NON_DETECT),
    levels = c(NON_DETECT, names)
  )
}
