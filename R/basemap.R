#' Choose a basemap
#'
#' Gives the `style` argument of the `map_*()` functions a basemap by name. None
#' needs an API key.
#'
#' The Esri basemaps are image tiles, which are not detailed everywhere. Past
#' `max_zoom` the last tiles are enlarged, rather than replaced with Esri's
#' "Map data not yet available" tiles. Check Esri's terms of use cover a map
#' before sharing it.
#'
#' @param name one of:
#'   * `"satellite"`: Esri satellite and aerial imagery.
#'   * `"hybrid"`: the same imagery with place names and boundaries.
#'   * `"topographic"`: Esri topographic map.
#'   * `"streets"`: Esri street map.
#'   * `"light"`: CARTO Positron, the default of the `map_*()` functions.
#'   * `"dark"`: CARTO Dark Matter.
#' @param max_zoom closest zoom to request Esri tiles at. Default `NULL` uses 18
#'   for imagery and 16 for the other maps, which suits regional sites. Cities
#'   often have imagery to 20. Not used by the CARTO basemaps.
#'
#' @returns A map style, for the `style` argument of the `map_*()` functions,
#'   [mapgl::maplibre()] or [mapgl::set_style()].
#' @export
#'
#' @examples
#' map_locations(gRs::gRs_data, style = basemap("satellite"))
#'
#' # closer imagery, where it is available
#' map_locations(gRs::gRs_data, style = basemap("hybrid", max_zoom = 20))
basemap <- function(
  name = c("satellite", "hybrid", "topographic", "streets", "light", "dark"),
  max_zoom = NULL
) {
  name <- rlang::arg_match(name)
  if (!is.null(max_zoom) && !rlang::is_bare_numeric(max_zoom, n = 1)) {
    cli::cli_abort("{.arg max_zoom} must be a single number.")
  }

  switch(
    name,
    satellite = esri_raster_style("World_Imagery", max_zoom %||% 18),
    hybrid = esri_raster_style(
      c("World_Imagery", "Reference/World_Boundaries_and_Places"),
      max_zoom %||% 18
    ),
    topographic = esri_raster_style("World_Topo_Map", max_zoom %||% 16),
    streets = esri_raster_style("World_Street_Map", max_zoom %||% 16),
    light = mapgl::carto_style("positron"),
    dark = mapgl::carto_style("dark-matter")
  )
}

# As each service asks to be credited.
ESRI_ATTRIBUTION <- c(
  "World_Imagery" =
    "Esri, Vantor, Earthstar Geographics, and the GIS User Community",
  "Reference/World_Boundaries_and_Places" =
    "Esri, HERE, Garmin, &copy; OpenStreetMap contributors",
  "World_Topo_Map" = paste(
    "Esri, HERE, Garmin, Intermap, increment P Corp., GEBCO, USGS, FAO, NPS,",
    "NRCAN, GeoBase, IGN, Kadaster NL, Ordnance Survey, METI,",
    "&copy; OpenStreetMap contributors, and the GIS User Community"
  ),
  "World_Street_Map" = paste(
    "Esri, HERE, Garmin, USGS, Intermap, INCREMENT P, NRCan, METI, NGCC,",
    "&copy; OpenStreetMap contributors, and the GIS User Community"
  )
)

#' A map style of Esri image tiles, first service at the bottom
#' @noRd
esri_raster_style <- function(services, max_zoom) {
  ids <- paste0("esri-", seq_along(services))
  list(
    version = 8,
    # Image tiles carry no fonts, which the location labels need.
    glyphs = "https://tiles.basemaps.cartocdn.com/fonts/{fontstack}/{range}.pbf",
    sources = services |>
      purrr::map(\(service) {
        list(
          type = "raster",
          tiles = list(paste0(
            "https://server.arcgisonline.com/ArcGIS/rest/services/",
            service, "/MapServer/tile/{z}/{y}/{x}"
          )),
          tileSize = 256,
          maxzoom = max_zoom,
          attribution = ESRI_ATTRIBUTION[[service]]
        )
      }) |>
      rlang::set_names(ids),
    layers = purrr::map(ids, \(id) list(id = id, type = "raster", source = id))
  )
}
