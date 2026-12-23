#' Map Mann-Kendall trends
#'
#' Colours each location by the trend [gRs::mann_kendall_test()] found for one
#' analyte. The coordinates are taken from the results nested in its `data`
#' column unless `coords` is given.
#'
#' The legend shows all six trends, whether or not `data` has them, so maps of
#' different analytes can be compared.
#'
#' Click a location for its statistics and a chart of the results tested. They
#' are charted as reported, whatever `lor_multiplier` the test used, with
#' non-detects hollow. Hover over a point for its date and result. The chart
#' needs the `data` column, with its results in `concentration` and their dates
#' in `date` or `sampled_date_time`.
#'
#' A trend tested on dissolved and other results together is an error. Filter
#' `fraction` before running the test. This is read from the `data` column, so
#' without it the fractions cannot be checked and a warning is given.
#'
#' @inheritParams map_locations
#' @param data tibble from [gRs::mann_kendall_test()].
#' @param filter_analyte the `chem_name` to map. Only needed where `data`
#'   holds more than one.
#' @param chart show a timeseries chart in each popup. Default `TRUE`.
#' @param colours optional colours for the trends. Any of:
#'   * the name of a palette in [grDevices::hcl.pals()] or
#'     [grDevices::palette.pals()], e.g. `"RdBu"`. It colours the increasing and
#'     decreasing trends, and the others stay grey.
#'   * a vector of six hex codes or colour names, in the order
#'     [gRs::mann_kendall_heatmap()] takes them: Increasing, Probably
#'     Increasing, No Significant Trend, Stable, Probably Decreasing,
#'     Decreasing.
#'   * a vector named by trend, e.g. `c(Increasing = "#dc3c3d")`, to set only
#'     some.
#'
#' @inherit map_locations return
#' @export
#'
#' @examples
#' gRs::gRs_data |>
#'   gRs::mann_kendall_test() |>
#'   map_trends(filter_analyte = "Phosphorus")
map_trends <- function(
  data,
  filter_analyte = NULL,
  coords = NULL,
  crs = NULL,
  labels = TRUE,
  radius = 9,
  style = NULL,
  colours = NULL,
  chart = TRUE,
  ...
) {
  check_map_options(...)
  check_columns(
    data,
    c("location_code", "chem_name", "trend", "p_value", "tau_statistic")
  )
  data <- data |>
    with_text_codes() |>
    filter_one_analyte(filter_analyte)
  unit <- one_unit(data)

  if (is.null(coords)) {
    check_columns(data, "data")
  }
  fraction <- NULL
  if ("data" %in% names(data)) {
    tested <- data |>
      dplyr::select("location_code", "data") |>
      tidyr::unnest("data")
    fraction <- one_fraction(tested, before = "testing for trends")
    coords <- coords %||% tested
  } else {
    cli::cli_warn(c(
      "The fractions behind these trends cannot be checked.",
      "i" = "Keep the {.field data} column of {.fn gRs::mann_kendall_test}."
    ))
  }

  charts <- purrr::map(seq_len(nrow(data)), \(i) {
    if (chart && "data" %in% names(data)) {
      trend_chart(
        data$data[[i]],
        unit = unit,
        label = paste(data$chem_name[[i]], "at", data$location_code[[i]])
      )
    }
  })

  trends <- data |>
    dplyr::transmute(
      .data$location_code,
      .class = dplyr::coalesce(as.character(.data$trend), "Not calculated"),
      .tooltip = paste0(.data$location_code, ": ", .data$.class),
      .popup = purrr::map_chr(seq_along(.data$.class), \(i) {
        popup_html(
          .data$location_code[[i]],
          popup_rows(c(
            "Analyte" = .data$chem_name[[i]],
            "p-value" = format_number(.data$p_value[[i]]),
            "Kendall's tau" = format_number(.data$tau_statistic[[i]]),
            "S-statistic" = pluck_text(.env$data, "S_statistic", i),
            "Samples" = pluck_text(.env$data, "n_samples", i)
          )),
          subtitle = .data$.class[[i]],
          chart = .env$charts[[i]]
        )
      })
    )

  palette <- trend_palette(colours)
  location_points(data, coords = coords, crs = crs) |>
    dplyr::inner_join(trends, by = "location_code") |>
    draw_points(
      palette = palette,
      hollow = "Not calculated",
      always = setdiff(names(palette), "Not calculated"),
      legend_title = data$chem_name[[1]],
      legend_subtitle = paste(
        c(fraction, "Mann-Kendall trend"),
        collapse = ", "
      ),
      labels = labels,
      radius = radius,
      style = style,
      ...
    )
}
