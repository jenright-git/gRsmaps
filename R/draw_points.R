#' Draw classed points on a map
#'
#' The one place maps are drawn, so every `map_*()` function looks the same.
#'
#' @param points `sf` points with `location_code`, `.class`, `.tooltip` and
#'   `.popup`
#' @param palette named colours, one per class, in legend order
#' @param hollow class drawn as a ring
#' @param legend_title,legend_subtitle legend text; no title, no legend
#' @noRd
draw_points <- function(
  points,
  palette,
  hollow = NULL,
  legend_title = NULL,
  legend_subtitle = NULL,
  labels = TRUE,
  radius = 8,
  style = NULL,
  bounds = NULL,
  ...
) {
  shown <- palette[names(palette) %in% points$.class]

  # First in the legend is drawn on top.
  points <- points |>
    dplyr::mutate(
      .colour = unname(palette[.data$.class]),
      .stroke = dplyr::if_else(
        .data$.class %in% hollow, "#666666", "#ffffff"
      ),
      .order = -match(.data$.class, names(palette)),
      .tooltip = htmltools::htmlEscape(.data$.tooltip)
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "location_code", ".class", ".colour", ".stroke", ".order",
        ".tooltip", ".popup"
      ))
    )

  # Bounds would override a centre or zoom.
  if (!any(c("center", "zoom") %in% ...names())) {
    bounds <- bounds %||% padded_bounds(points)
  }

  map <- mapgl::maplibre(
    style = style %||% mapgl::carto_style("positron"),
    bounds = bounds,
    ...
  ) |>
    mapgl::add_circle_layer(
      id = "locations",
      source = points,
      circle_color = mapgl::get_column(".colour"),
      circle_radius = radius,
      circle_stroke_color = mapgl::get_column(".stroke"),
      circle_stroke_width = 1.5,
      circle_sort_key = mapgl::get_column(".order"),
      tooltip = ".tooltip",
      popup = ".popup"
    )

  if (labels) {
    map <- map |>
      mapgl::add_symbol_layer(
        id = "location-labels",
        source = points,
        text_field = mapgl::get_column("location_code"),
        text_font = list("Open Sans Regular"),
        text_size = 11,
        text_variable_anchor = c("top", "bottom", "right", "left"),
        text_radial_offset = 1,
        text_color = "#191919",
        text_halo_color = "#ffffff",
        text_halo_width = 1.5
      )
  }

  if (!is.null(legend_title)) {
    title <- htmltools::htmlEscape(legend_title)
    if (!is.null(legend_subtitle)) {
      title <- paste0(
        title, "<br><small>", htmltools::htmlEscape(legend_subtitle), "</small>"
      )
    }
    map <- map |>
      mapgl::add_categorical_legend(
        legend_title = title,
        values = htmltools::htmlEscape(names(shown)),
        colors = unname(shown),
        patch_shape = "circle",
        position = "top-left",
        style = mapgl::legend_style(
          element_border_color = "#666666",
          element_border_width = 1
        )
      )
  }

  map |>
    mapgl::add_navigation_control() |>
    mapgl::add_fullscreen_control() |>
    mapgl::add_scale_control(position = "bottom-left")
}

#' Bounding box with room for the outer points and their labels
#' @noRd
padded_bounds <- function(points) {
  box <- sf::st_bbox(points)
  pad <- max(0.002, 0.15 * max(box[["xmax"]] - box[["xmin"]],
                               box[["ymax"]] - box[["ymin"]]))
  unname(c(box[1:2] - pad, box[3:4] + pad))
}

#' A popup: location, optional subtitle, then a table of rows
#' @noRd
popup_html <- function(title, rows = NULL, subtitle = NULL) {
  paste0(
    "<div style='font-size:12px;line-height:1.4'>",
    "<div style='font-size:14px;font-weight:600'>",
    htmltools::htmlEscape(title), "</div>",
    if (!is.null(subtitle)) {
      paste0("<div>", htmltools::htmlEscape(subtitle), "</div>")
    },
    if (!is.null(rows)) paste0("<table>", rows, "</table>"),
    "</div>"
  )
}

#' Table rows from a named character vector, skipping missing values
#' @noRd
popup_rows <- function(values) {
  values <- values[!is.na(values)]
  if (length(values) == 0) {
    return(NULL)
  }
  paste0(
    "<tr><td style='padding-right:8px;color:#666666'>",
    htmltools::htmlEscape(names(values)), "</td><td>",
    htmltools::htmlEscape(values), "</td></tr>",
    collapse = ""
  )
}
