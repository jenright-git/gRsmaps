#' Map sampling locations
#'
#' @inheritParams location_points
#' @param colour_col optional column to colour locations by, e.g.
#'   `monitoring_zone`. Can be given with or without quotes. Where a location
#'   holds several values, the first is used.
#' @param labels show the location code beside each point. Default `TRUE`.
#' @param radius point radius in pixels.
#' @param style basemap style, e.g. `basemap("satellite")`. Default `NULL` uses
#'   the CARTO Positron basemap, which needs no API key.
#' @param colours optional colours for the values of `colour_col`, in
#'   alphabetical order. Either the name of a palette in [grDevices::hcl.pals()]
#'   or [grDevices::palette.pals()], or a vector of hex codes or colour names.
#'   Name the vector by value, e.g. `c(River = "#257de0")`, to set only some.
#' @param ... further arguments to [mapgl::maplibre()], e.g. `height`, or
#'   `bounds`, `center` and `zoom` to replace the default view.
#'
#' @returns A `maplibregl` htmlwidget. Add to it with other \pkg{mapgl}
#'   functions, save it as a web page with `htmlwidgets::saveWidget()`, or as a
#'   figure for a report with [map_to_figure()]. Drag a legend by its
#'   title to move it. Where it lists classes, click one to hide or show its
#'   points, or double-click it to show only those.
#' @export
#'
#' @examples
#' map_locations(gRs::gRs_data)
#' map_locations(gRs::gRs_data, colour_col = monitoring_zone)
#' map_locations(
#'   gRs::gRs_data,
#'   colour_col = monitoring_zone,
#'   colours = "Dark 2"
#' )
map_locations <- function(
  data,
  colour_col = NULL,
  coords = NULL,
  crs = NULL,
  labels = TRUE,
  radius = 8,
  style = NULL,
  colours = NULL,
  ...
) {
  check_map_options(...)
  check_columns(data, "location_code")
  data <- with_text_codes(data)
  points <- location_points(data, coords = coords, crs = crs)
  colour_q <- rlang::enquo(colour_col)
  colour_name <- if (!rlang::quo_is_null(colour_q)) rlang::as_name(colour_q)

  if (is.null(colour_name)) {
    group <- rep("Location", nrow(points))
  } else {
    check_columns(data, colour_name)
    first <- match(points$location_code, data$location_code)
    group <- as.character(data[[colour_name]][first])
    group <- dplyr::coalesce(group, "Not recorded")
  }

  groups <- sort(unique(group))
  if (is.null(colours) && length(groups) > length(LOCATION_COLOURS)) {
    cli::cli_abort(c(
      "{.arg colour_col} has {length(groups)} values. At most
       {length(LOCATION_COLOURS)} can be told apart on a map.",
      "i" = "Set {.arg colours} to map them all anyway."
    ))
  }
  palette <- location_palette(groups, colours)

  details <- intersect(LOCATION_DETAILS, names(points))
  values <- sf::st_drop_geometry(points)[details]

  points |>
    dplyr::mutate(
      .class = group,
      .tooltip = .data$location_code,
      .popup = purrr::map_chr(seq_along(group), \(i) {
        popup_html(
          points$location_code[[i]],
          popup_rows(rlang::set_names(
            purrr::map_chr(values, \(x) as.character(x[[i]])),
            gsub("_", " ", details)
          ))
        )
      })
    ) |>
    draw_points(
      palette = palette,
      legend_title = colour_name,
      labels = labels,
      radius = radius,
      style = style,
      ...
    )
}
