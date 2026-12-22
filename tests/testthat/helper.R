phosphorus <- function(criteria = NULL) {
  data <- dplyr::filter(gRs::gRs_data, chem_name == "Phosphorus")
  if (!is.null(criteria)) data$criteria <- criteria
  data
}

# What the map was given to draw, one row per location
drawn <- function(map) {
  layer <- purrr::detect(map$x$layers, \(x) x$id == "locations")
  jsonlite::fromJSON(layer$source$data)$features$properties |>
    dplyr::as_tibble()
}

legend_html <- function(map) paste(unlist(map$x$legend_html), collapse = "")
