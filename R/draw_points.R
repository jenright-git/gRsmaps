#' Draw classed points on a map
#'
#' The one place maps are drawn, so every `map_*()` function looks the same.
#'
#' @param points `sf` points with `location_code`, `.class`, `.tooltip` and
#'   `.popup`
#' @param palette named colours, one per class, in legend order
#' @param hollow class drawn as a ring
#' @param always classes the legend shows even where no point has them
#' @param legend_title,legend_subtitle legend text; no title, no legend
#' @param colour,stroke,radius,label_offset a value, or a mapgl expression
#' @noRd
draw_points <- function(
  points,
  palette,
  hollow = NULL,
  always = NULL,
  legend_title = NULL,
  legend_subtitle = NULL,
  labels = TRUE,
  radius = 8,
  style = NULL,
  bounds = NULL,
  colour = mapgl::get_column(".colour"),
  stroke = mapgl::get_column(".stroke"),
  label_offset = 1,
  ...,
  call = rlang::caller_env()
) {
  if (is.numeric(radius) && length(radius) != 1) {
    cli::cli_abort(
      "{.arg radius} must be a single number.",
      call = call
    )
  }
  shown <- palette[names(palette) %in% c(points$.class, always)]

  # First in the legend is drawn on top.
  points <- points |>
    dplyr::mutate(
      .colour = unname(palette[.data$.class]),
      .stroke = dplyr::if_else(
        .data$.class %in% hollow,
        "#666666",
        stroke_colour(.data$.colour)
      ),
      .order = -match(.data$.class, names(palette)),
      .tooltip = htmltools::htmlEscape(.data$.tooltip)
    ) |>
    dplyr::select(
      dplyr::all_of(c(
        "location_code", ".class", ".colour", ".stroke", ".order",
        ".tooltip", ".popup"
      )),
      dplyr::any_of(c("concentration", ".value", ".size", ".step"))
    )

  # Small points are drawn over large ones.
  if (".size" %in% names(points)) {
    points$.order <- -points$.size
  }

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
      circle_color = colour,
      circle_radius = radius,
      circle_stroke_color = stroke,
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
        text_radial_offset = label_offset,
        text_color = "#191919",
        text_halo_color = "#ffffff",
        text_halo_width = 1.5
      )
  }

  if (!is.null(legend_title)) {
    map <- map |>
      mapgl::add_categorical_legend(
        legend_title = legend_heading(legend_title, legend_subtitle),
        values = htmltools::htmlEscape(names(shown)),
        colors = unname(shown),
        patch_shape = "circle",
        position = "top-left",
        draggable = TRUE,
        style = legend_look(),
        layer_id = c("locations", if (labels) "location-labels"),
        interactive = length(shown) > 1,
        filter_column = ".class",
        filter_values = names(shown)
      ) |>
      htmlwidgets::onRender(LEGEND_DOUBLE_CLICK)
  }

  map |>
    mapgl::add_navigation_control() |>
    mapgl::add_fullscreen_control() |>
    mapgl::add_scale_control(position = "bottom-left")
}

# mapgl hides or shows a class when it is clicked. A double-click shows only
# that class, or every class where it was already alone.
LEGEND_DOUBLE_CLICK <- r"(function(el) {
  const itemAt = (e) => e.target.closest('.legend-item[data-enabled]');
  const isShown = (item) => item.dataset.enabled === 'true';
  el.addEventListener('mouseover', (e) => {
    const item = itemAt(e);
    if (item) item.title = 'Click to hide or show. Double-click to show only this.';
  });
  el.addEventListener('dblclick', (e) => {
    const item = itemAt(e);
    if (!item) return;
    e.stopPropagation();
    const items = [...item.closest('.mapboxgl-legend')
      .querySelectorAll('.legend-item[data-enabled]')];
    const alone = items.every((x) => isShown(x) === (x === item));
    items.forEach((x) => {
      if (isShown(x) !== (alone || x === item)) x.click();
    });
  });
})"

#' An outline that shows around pale points
#' @noRd
stroke_colour <- function(colours) {
  dplyr::if_else(lightness(colours) > 0.85, "#666666", "#ffffff")
}

#' Legends solid enough to read over imagery
#' @noRd
legend_look <- function(...) {
  mapgl::legend_style(
    background_color = "#ffffff",
    background_opacity = 0.9,
    element_border_color = "#666666",
    element_border_width = 1,
    ...
  )
}

#' @noRd
legend_heading <- function(title, subtitle = NULL) {
  title <- htmltools::htmlEscape(title)
  if (is.null(subtitle) || subtitle == "") {
    return(title)
  }
  paste0(title, "<br><small>", htmltools::htmlEscape(subtitle), "</small>")
}

#' Bounding box with room for the outer points and their labels
#' @noRd
padded_bounds <- function(points) {
  box <- sf::st_bbox(points)
  pad <- max(0.002, 0.15 * max(box[["xmax"]] - box[["xmin"]],
                               box[["ymax"]] - box[["ymin"]]))
  unname(c(box[1:2] - pad, box[3:4] + pad))
}

#' A popup: location, optional subtitle and chart, then a table of rows
#' @noRd
popup_html <- function(title, rows = NULL, subtitle = NULL, chart = NULL) {
  paste0(
    "<div style='font-size:12px;line-height:1.4'>",
    "<div style='font-size:14px;font-weight:600'>",
    htmltools::htmlEscape(title), "</div>",
    if (!is.null(subtitle)) {
      paste0("<div>", htmltools::htmlEscape(subtitle), "</div>")
    },
    chart,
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
