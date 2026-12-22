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
#'   breaks = c(0.01, 0.025)
#' )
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
  ...
) {
  check_columns(data, CHEMISTRY_COLUMNS)
  data <- data |>
    with_text_codes() |>
    filter_one_analyte(filter_analyte)
  measured <- dplyr::filter(data, !is.na(.data$concentration))
  unit <- one_unit(measured)
  fraction <- one_fraction(measured)

  highest <- max_by_location(data, {{ round_col }}, round)
  subtitle <- paste(c(fraction, round_label(highest)), collapse = ", ")
  highest <- highest |>
    dplyr::arrange(dplyr::desc(.data$concentration)) |>
    dplyr::distinct(.data$location_code, .keep_all = TRUE)

  detected <- highest$detect_flag %in% "Y"
  classes <- concentration_classes(highest$concentration, detected, breaks)
  results <- format_result(highest)
  fractions <- fraction_names(highest)

  points <- highest |>
    dplyr::transmute(
      .data$location_code,
      .class = as.character(classes),
      .tooltip = paste0(.data$location_code, ": ", results),
      .popup = purrr::map_chr(seq_along(results), \(i) {
        popup_html(
          .data$location_code[[i]],
          popup_rows(c(
            "Analyte" = data$chem_name[[1]],
            "Highest result" = results[[i]],
            "Fraction" = fractions[[i]],
            "Sampled" = pluck_text(highest, "date", i),
            "Sample" = pluck_text(highest, "field_id", i)
          ))
        )
      })
    )

  location_points(highest, coords = coords %||% data, crs = crs) |>
    dplyr::inner_join(points, by = "location_code") |>
    draw_points(
      palette = concentration_palette(levels(classes)),
      hollow = NON_DETECT,
      legend_title = paste0(data$chem_name[[1]], " (", unit, ")"),
      legend_subtitle = subtitle,
      labels = labels,
      radius = radius,
      style = style,
      ...
    )
}

NON_DETECT <- "Non-detect"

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
