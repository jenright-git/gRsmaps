#' Add a north arrow to a map
#'
#' Unlike the compass of the zoom control, the arrow is kept by
#' [map_to_figure()]. It turns with the map.
#'
#' @param map a map from one of the `map_*()` functions, or
#'   [mapgl::maplibre()].
#' @param position corner to place the arrow in: `"top-right"` (default),
#'   `"top-left"`, `"bottom-right"` or `"bottom-left"`.
#' @param size height of the arrow in pixels.
#'
#' @returns The map, with a north arrow.
#' @export
#'
#' @examples
#' map_locations(gRs::gRs_data) |>
#'   north_arrow()
north_arrow <- function(
  map,
  position = c("top-right", "top-left", "bottom-right", "bottom-left"),
  size = 48
) {
  position <- rlang::arg_match(position)
  check_positive(size)
  if (!inherits(map, "maplibregl")) {
    cli::cli_abort(
      "{.arg map} must be a map from one of the {.code map_*()} functions."
    )
  }

  map |>
    mapgl::add_control(
      html = sprintf(NORTH_ARROW, size),
      position = position,
      # The class mapgl gives by default would add a box, and hide the arrow
      # from figures.
      className = "maplibregl-ctrl gRsmaps-north",
      id = "north_arrow"
    ) |>
    htmlwidgets::onRender(TURN_NORTH_ARROW)
}

# Outlined in white, to show over imagery.
NORTH_ARROW <- paste0(
  "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 32 48' height='%s' ",
  "role='img' aria-label='North arrow' style='display:block'>",
  "<g stroke='#ffffff' stroke-width='3' stroke-linejoin='round' ",
  "paint-order='stroke' fill='#191919'>",
  "<text x='16' y='13' text-anchor='middle' font-size='14' font-weight='700' ",
  "font-family='Arial, sans-serif'>N</text>",
  "<path d='M16 16 L27 45 L16 38 L5 45 Z'/></g>",
  "<path d='M16 19 L16 36.5 L7.5 42 Z' fill='#ffffff'/></svg>"
)

TURN_NORTH_ARROW <- r"(function(el) {
  const turn = () => {
    const arrow = el.querySelector('.gRsmaps-north svg');
    if (arrow) arrow.style.transform = `rotate(${-el.map.getBearing()}deg)`;
  };
  el.map.on('rotate', turn);
  el.map.on('idle', turn);
})"
