#' Map the concentrations of an analyte over time
#'
#' Adds a slider to the map [map_concentrations()] draws, which steps or plays
#' through the monitoring rounds so a plume can be followed. Each location is
#' coloured by its highest result in the round shown.
#'
#' Every round shares one set of colours and sizes, so a colour means the same
#' concentration throughout. By default the classes are split at the quartiles
#' of the detections in all of the rounds.
#'
#' Rounds run in date order. One named in text, e.g. `"2025 Q1"`, is placed by
#' the latest date sampled within it. Rounds with no result for the analyte are
#' left out.
#'
#' Total and dissolved results are never pooled, as in [map_concentrations()].
#'
#' @inheritParams map_concentrations
#' @param breaks concentrations to split the colour classes at, e.g. a
#'   guideline value. A class includes its upper break. Default `NULL` splits
#'   the detections of all rounds at their quartiles.
#' @param show_no_results show the locations in `data` with no result for the
#'   analyte in a round as grey points. Default `TRUE`, so a location that was
#'   not sampled is not mistaken for one where nothing was found. They are drawn
#'   at the smaller size where `radius` gives two.
#' @param animation_duration milliseconds to show each round for while playing.
#'
#' @inherit map_locations return
#' @export
#'
#' @seealso [map_concentrations()] to map a single round.
#' @examples
#' map_timeslider(gRs::gRs_data, filter_analyte = "Phosphorus")
#'
#' # sized and coloured by concentration
#' map_timeslider(
#'   gRs::gRs_data,
#'   filter_analyte = "Phosphorus",
#'   radius = c(5, 18),
#'   continuous = TRUE
#' )
map_timeslider <- function(
  data,
  filter_analyte = NULL,
  round_col = NULL,
  breaks = NULL,
  coords = NULL,
  crs = NULL,
  labels = TRUE,
  radius = 9,
  style = NULL,
  colours = NULL,
  continuous = FALSE,
  log_scale = TRUE,
  show_no_results = TRUE,
  animation_duration = 1000,
  ...
) {
  check_map_options(...)
  check_columns(data, CHEMISTRY_COLUMNS)
  check_breaks(breaks, continuous)
  all_data <- with_text_codes(data)
  data <- filter_one_analyte(all_data, filter_analyte)
  measured <- dplyr::filter(data, !is.na(.data$concentration))
  if (nrow(measured) == 0) {
    cli::cli_abort("{.val {data$chem_name[[1]]}} has no results to map.")
  }
  unit <- one_unit(measured)
  fraction <- one_fraction(measured)

  # gRs picks the column. Its warning about the latest round does not apply.
  latest <- suppressWarnings(max_by_location(measured, {{ round_col }}, NULL))
  round_name <- attr(latest, "round")$column
  rounds <- ordered_rounds(measured, round_name)
  if (length(rounds) < 2) {
    cli::cli_abort(c(
      "{.field {round_name}} holds only one round with results, so there is
       nothing to slide through.",
      "i" = "Use {.fn map_concentrations} to map a single round."
    ))
  }
  steps <- dplyr::tibble(.step = seq_along(rounds), .round = code_text(rounds))

  highest <- purrr::map(steps$.step, \(step) {
    measured |>
      max_by_location(!!round_name, rounds[[step]]) |>
      dplyr::mutate(.step = .env$step)
  }) |>
    purrr::list_rbind()

  draw_concentrations(
    highest,
    data = data,
    all_data = all_data,
    unit = unit,
    subtitle = fraction,
    breaks = breaks,
    coords = coords,
    crs = crs,
    radius = radius,
    colours = colours,
    continuous = continuous,
    log_scale = log_scale,
    show_no_results = show_no_results,
    steps = steps,
    labels = labels,
    style = style,
    ...
  ) |>
    mapgl::add_slider_control(
      layers = c("locations", if (labels) "location-labels"),
      property = ".step",
      values = steps$.step,
      labels = steps$.round,
      title = gsub("_", " ", round_name),
      play_button = TRUE,
      animation_duration = animation_duration,
      position = "bottom-left",
      background_color = "#ffffffe6",
      accent_color = "#257de0"
    )
}

#' The rounds of a table, earliest first
#'
#' Follows gRs, so the last is the round it takes as the latest.
#' @noRd
ordered_rounds <- function(data, round_name, call = rlang::caller_env()) {
  round <- data[[round_name]]
  if (inherits(round, "POSIXt")) {
    round <- as.Date(round)
  }
  if (inherits(round, "Date") || is.numeric(round)) {
    return(sort(unique(round)))
  }

  date_name <- c("date", "sampled_date_time") |>
    setdiff(round_name) |>
    purrr::detect(\(x) inherits(data[[x]], c("Date", "POSIXt")))
  sampled <- if (is.null(date_name)) NA else as.numeric(data[[date_name]])

  rounds <- dplyr::tibble(round = as.character(round), sampled = sampled) |>
    dplyr::filter(!is.na(.data$round)) |>
    dplyr::arrange(dplyr::desc(.data$sampled)) |>
    dplyr::distinct(.data$round, .keep_all = TRUE) |>
    dplyr::arrange(!is.na(.data$sampled), .data$sampled, .data$round)

  undated <- rounds$round[is.na(rounds$sampled)]
  if (length(undated) > 0) {
    cli::cli_warn(
      c(
        "{length(undated)} round{?s} ha{?s/ve} no sampling date, so {?it is/they
         are} placed first, by name: {.val {undated}}.",
        "i" = "Check the slider runs in the right order."
      ),
      call = call
    )
  }
  rounds$round
}
