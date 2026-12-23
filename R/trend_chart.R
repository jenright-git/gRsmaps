#' A small timeseries chart for a popup
#'
#' Drawn as an inline SVG, so it needs nothing more than the popup. Results are
#' drawn as reported, with non-detects hollow.
#'
#' @param series the results tested, from the `data` column of
#'   [gRs::mann_kendall_test()]
#' @param unit,label the unit of the results, and what the chart shows
#' @returns HTML, or `NULL` where there are not two dated results to draw
#' @noRd
trend_chart <- function(series, unit, label) {
  date_name <- c("date", "sampled_date_time") |>
    purrr::detect(\(x) inherits(series[[x]], c("Date", "POSIXt")))
  if (
    is.null(date_name) ||
      !all(c("concentration", "detect_flag") %in% names(series))
  ) {
    return(NULL)
  }

  points <- series |>
    dplyr::mutate(.date = as.Date(.data[[date_name]]), output_unit = unit) |>
    dplyr::filter(!is.na(.data$concentration))
  undated <- sum(is.na(points$.date))
  points <- points |>
    dplyr::filter(!is.na(.data$.date)) |>
    dplyr::arrange(.data$.date)
  if (dplyr::n_distinct(points$.date) < 2) {
    return(NULL)
  }

  ticks <- chart_ticks(points$concentration)
  tick_text <- format_number(ticks, digits = 7)
  left <- 8 + 6 * max(nchar(tick_text))
  right <- CHART_WIDTH - 8
  top <- 18
  bottom <- CHART_HEIGHT - 18
  place <- \(x, from, to) {
    round(to[[1]] + (x - from[[1]]) / diff(from) * diff(to), 1)
  }

  ends <- range(points$.date)
  x <- place(as.numeric(points$.date), as.numeric(ends), c(left + 4, right))
  y <- place(points$concentration, range(ticks), c(bottom, top))
  tick_y <- place(ticks, range(ticks), c(bottom, top))
  detected <- points$detect_flag %in% "Y"
  radius <- if (nrow(points) > 30) 2.5 else 4

  svg <- c(
    CHART_STYLE,
    # A margin on the chart itself would cut it off in screenshots.
    paste0(
      "<div style='margin:4px 0'><svg role='img' aria-label='",
      htmltools::htmlEscape(label, attribute = TRUE),
      "' width='", CHART_WIDTH, "' height='", CHART_HEIGHT,
      "' style='display:block' font-size='10' fill='#666666'>"
    ),
    paste0("<text x='0' y='9'>", htmltools::htmlEscape(unit), "</text>"),
    paste0(
      "<line x1='", left, "' x2='", right, "' y1='", tick_y, "' y2='", tick_y,
      "' stroke='#e3e3e3'/><text x='", left - 5, "' y='", tick_y + 3.5,
      "' text-anchor='end'>", tick_text, "</text>"
    ),
    paste0(
      "<text x='", c(left, right), "' y='", CHART_HEIGHT - 3,
      "' text-anchor='", c("start", "end"), "'>", chart_date(ends), "</text>"
    ),
    paste0(
      "<polyline fill='none' stroke='", CHART_COLOUR,
      "' stroke-width='1.5' stroke-linejoin='round' points='",
      paste(x, y, sep = ",", collapse = " "), "'/>"
    ),
    # The clear circle is an easier target to hover over.
    paste0(
      "<g class='grs-point'><text x='", right, "' y='9'>",
      htmltools::htmlEscape(
        paste0(chart_date(points$.date), ": ", format_result(points))
      ),
      "</text><circle cx='", x, "' cy='", y,
      "' r='9' fill='transparent'/><circle cx='", x, "' cy='", y, "' r='",
      radius, "' fill='", dplyr::if_else(detected, CHART_COLOUR, "#ffffff"),
      "' stroke='", dplyr::if_else(detected, "#ffffff", CHART_COLOUR),
      "' stroke-width='", dplyr::if_else(detected, 1, 1.5), "'/></g>"
    ),
    "</svg></div>"
  )

  notes <- c(
    if (!all(detected)) "Hollow points are non-detects.",
    if (undated > 0) paste("Results without a date, not shown:", undated)
  )
  paste(
    c(
      svg,
      paste0(
        "<div style='font-size:11px;color:#666666'>", notes, "</div>",
        recycle0 = TRUE
      )
    ),
    collapse = ""
  )
}

CHART_WIDTH <- 260
CHART_HEIGHT <- 130
CHART_COLOUR <- "#257de0"

# Shows the result of the point hovered over above the chart.
CHART_STYLE <- paste0(
  "<style>.grs-point text{display:none;text-anchor:end;fill:#191919;",
  "font-weight:600}.grs-point:hover text{display:block}",
  ".grs-point:hover circle:last-child{stroke:#191919}</style>"
)

#' Axis ticks from zero, unless that would flatten results far from it
#' @noRd
chart_ticks <- function(values) {
  limits <- range(values)
  if (limits[[1]] >= 0 && limits[[1]] < limits[[2]] / 2) {
    limits[[1]] <- 0
  }
  if (limits[[1]] == limits[[2]]) {
    limits <- range(0, limits, if (limits[[1]] == 0) 1)
  }
  pretty(limits, n = 3)
}

#' @noRd
chart_date <- function(x) format(x, "%d %b %Y")
