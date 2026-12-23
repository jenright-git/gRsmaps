#' Map guideline exceedances
#'
#' Colours each location by how a monitoring round compares against the
#' guideline joined on by [gRs::join_action_levels()]. The verdicts are read
#' from [gRs::exceedance_summary()], so the map and the tables agree. Click a
#' location for the results behind its colour, worst first.
#'
#' A location is given the first of these that applies:
#'
#' * **Exceeds guideline**: at least one result exceeded.
#' * **LOR above guideline**: a non-detect's limit of reporting is too high to
#'   show it met the guideline.
#' * **Within guideline**: results were compared and none exceeded.
#' * **No guideline**: there are results, but none had a guideline.
#' * **No results**: the location is in `data`, but has no result in the round.
#'
#' @inheritParams map_concentrations
#' @param data chemistry tibble with a guideline set joined on by
#'   [gRs::join_action_levels()].
#' @param filter_analyte `chem_name`s to compare. Default `NULL`, all of them.
#' @param criteria_col name of the column holding the guideline value, matching
#'   the `value_col` it was joined under. Can be given with or without quotes.
#'   Default `criteria`.
#' @param colours optional colours for the classes. Any of:
#'   * the name of a palette in [grDevices::hcl.pals()] or
#'     [grDevices::palette.pals()], e.g. `"RdYlGn"`. It colours the first three
#'     classes above, and the others stay grey and hollow.
#'   * a vector of four hex codes or colour names, for every class but
#'     "No results", in the order above.
#'   * a vector named by class, e.g. `c("Within guideline" = "#008a17")`, to
#'     set only some.
#' @param radius point radius in pixels.
#'
#' @inherit map_locations return
#' @export
#'
#' @examples
#' # a made-up guideline value
#' compared <- gRs::gRs_data |>
#'   dplyr::filter(chem_name == "Phosphorus") |>
#'   dplyr::mutate(criteria = 0.02)
#' map_exceedances(compared)
#' map_exceedances(compared, colours = c("Within guideline" = "#008a17"))
#'
#' \dontrun{
#' chem <- gRs::data_processor("davLChem1_Chemistry.xlsx")
#' anzg <- gRs::action_level_processor("ANZG 95 Marine.xlsx", name = "ANZG 95%")
#'
#' chem |>
#'   gRs::join_action_levels(anzg) |>
#'   map_exceedances()
#' }
map_exceedances <- function(
  data,
  filter_analyte = NULL,
  round_col = NULL,
  round = NULL,
  criteria_col = criteria,
  coords = NULL,
  crs = NULL,
  labels = TRUE,
  radius = 9,
  style = NULL,
  colours = NULL,
  ...
) {
  check_map_options(...)
  criteria_name <- rlang::as_name(rlang::enquo(criteria_col))
  check_columns(data, c(CHEMISTRY_COLUMNS, criteria_name))
  if (dplyr::n_distinct(data[["criteria_set"]]) > 1) {
    cli::cli_abort(c(
      "{.arg data} holds more than one guideline set.",
      "i" = "Filter {.field criteria_set} to one set before mapping."
    ))
  }

  data <- with_text_codes(data)
  compared <- data |>
    filter_analytes(filter_analyte) |>
    dplyr::mutate(
      .row = dplyr::row_number(),
      .has_guideline = !is.na(.data[[criteria_name]])
    )

  # Asked twice, so a raised LOR can be told from an exceedance.
  exceeding <- \(include_lor) {
    gRs::exceedance_summary(
      compared,
      round_col = {{ round_col }},
      round = round,
      criteria_col = !!criteria_name,
      include_lor = include_lor,
      quiet = TRUE
    )
  }
  exceeded <- exceeding(FALSE)
  flagged <- exceeding(TRUE) |>
    dplyr::mutate(
      .exceeds = .data$.row %in% exceeded$.row,
      .ratio = .data$concentration / .data[[criteria_name]]
    ) |>
    dplyr::arrange(dplyr::desc(.data$.exceeds), dplyr::desc(.data$.ratio))

  status <- compared |>
    max_by_location({{ round_col }}, round, group_vars = ".has_guideline") |>
    dplyr::summarise(
      .class = if (any(.data$.has_guideline)) {
        "Within guideline"
      } else {
        "No guideline"
      },
      .by = "location_code"
    ) |>
    dplyr::mutate(
      .class = dplyr::case_when(
        .data$location_code %in% exceeded$location_code ~ "Exceeds guideline",
        .data$location_code %in% flagged$location_code ~ "LOR above guideline",
        .default = .data$.class
      )
    )

  location_points(data, coords = coords, crs = crs) |>
    dplyr::left_join(status, by = "location_code") |>
    dplyr::mutate(
      .class = dplyr::coalesce(.data$.class, "No results"),
      .tooltip = paste0(.data$location_code, ": ", .data$.class),
      .popup = purrr::map2_chr(.data$location_code, .data$.class, \(loc, cls) {
        popup_html(
          loc,
          exceedance_rows(
            dplyr::filter(flagged, .data$location_code == loc),
            criteria_name
          ),
          subtitle = cls
        )
      })
    ) |>
    draw_points(
      palette = exceedance_palette(colours),
      hollow = "No results",
      legend_title = "Guideline exceedances",
      legend_subtitle = round_label(exceeded),
      labels = labels,
      radius = radius,
      style = style,
      ...
    )
}

#' Popup rows for the flagged results of one location
#' @noRd
exceedance_rows <- function(flagged, criteria_name, max_rows = 10) {
  if (nrow(flagged) == 0) {
    return(NULL)
  }
  shown <- dplyr::slice_head(flagged, n = max_rows)
  rows <- rlang::set_names(
    paste0(
      format_result(shown),
      " (guideline ",
      format_number(shown[[criteria_name]], digits = 7),
      ")"
    ),
    analyte_names(shown)
  )
  extra <- nrow(flagged) - nrow(shown)
  popup_rows(c(rows, if (extra > 0) c("and" = paste(extra, "more"))))
}
