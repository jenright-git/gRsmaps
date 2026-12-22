#' Location points from a gRs table
#'
#' Builds one point per `location_code`, ready to map. The coordinates carried
#' through by [gRs::data_processor()] are used by default. Tables without them
#' can take their coordinates from a separate table through `coords`, such as
#' `esdatr::get_esdat_locations()` or `AEQuIS::get_equis_locations()`.
#'
#' Latitude and longitude are used where present. Otherwise eastings and
#' northings are converted, which needs their coordinate system: either from
#' the `geo_wkid` column AEQuIS returns, or from `crs`. It is never guessed.
#'
#' @param data chemistry tibble from [gRs::data_processor()], or any table with
#'   a `location_code` column.
#' @param coords optional data frame or `sf` points holding the coordinates of
#'   each location. Default `NULL`, which uses the coordinates in `data`.
#' @param crs EPSG code of the eastings and northings, e.g. `mga_crs(56)`.
#'
#' @returns An `sf` tibble in EPSG:4326 with one row per location, and
#'   `site_id`, `monitoring_zone` and `location_type` where `data` has them.
#'   Locations without usable coordinates are dropped with a warning.
#' @export
#'
#' @seealso [mga_crs()] for the EPSG code of an MGA zone.
#' @examples
#' location_points(gRs::gRs_data)
location_points <- function(data, coords = NULL, crs = NULL) {
  check_columns(data, "location_code")

  locations <- data |>
    dplyr::as_tibble() |>
    dplyr::select(dplyr::any_of(c("location_code", LOCATION_DETAILS))) |>
    with_text_codes() |>
    dplyr::filter(!is.na(.data$location_code)) |>
    dplyr::distinct(.data$location_code, .keep_all = TRUE)

  found <- (coords %||% data) |>
    standardise_coords() |>
    dplyr::filter(.data$location_code %in% locations$location_code) |>
    to_lonlat(crs) |>
    dplyr::filter(!is.na(.data$longitude)) |>
    dplyr::distinct()

  conflicts <- unique(found$location_code[duplicated(found$location_code)])
  if (length(conflicts) > 0) {
    cli::cli_warn(c(
      "{length(conflicts)} location{?s} ha{?s/ve} more than one set of
       coordinates: {.val {conflicts}}.",
      "i" = "The first set is mapped."
    ))
  }

  missing <- setdiff(locations$location_code, found$location_code)
  if (nrow(found) == 0) {
    cli::cli_abort(c(
      "No location in {.arg data} has coordinates.",
      "i" = "Supply a table of coordinates with {.arg coords}."
    ))
  }
  if (length(missing) > 0) {
    cli::cli_warn(
      "{length(missing)} location{?s} without coordinates {?is/are} not
       mapped: {.val {missing}}."
    )
  }

  locations |>
    dplyr::inner_join(
      dplyr::distinct(found, .data$location_code, .keep_all = TRUE),
      by = "location_code"
    ) |>
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
}

#' EPSG code of an MGA zone
#'
#' @param zone MGA zone, e.g. `56` for Sydney and Brisbane.
#' @param datum `"GDA2020"` (default) or `"GDA94"`.
#'
#' @returns An integer EPSG code.
#' @export
#'
#' @examples
#' mga_crs(56)
#' mga_crs(55, "GDA94")
mga_crs <- function(zone, datum = c("GDA2020", "GDA94")) {
  datum <- rlang::arg_match(datum)
  if (length(zone) != 1 || !zone %in% 49:56) {
    cli::cli_abort("{.arg zone} must be a single MGA zone from 49 to 56.")
  }
  as.integer(zone + if (datum == "GDA2020") 7800 else 28300)
}

# Location columns worth carrying onto a map.
LOCATION_DETAILS <- c("site_id", "monitoring_zone", "location_type")

# Names the esdat and EQuIS location tables use, best first.
COORD_ALIASES <- list(
  location_code = c("sys_loc_code", "loc_code", "code"),
  longitude = c("lon", "long", "lng"),
  latitude = "lat",
  x_coord = c("x_coordinate", "easting", "geo_x"),
  y_coord = c("y_coordinate", "northing", "geo_y"),
  epsg = "geo_wkid"
)

#' Put a coordinate table into the column names gRs uses
#' @noRd
standardise_coords <- function(coords, call = rlang::caller_env()) {
  if (inherits(coords, "sf")) {
    if (is.na(sf::st_crs(coords)) || !all(sf::st_is(coords, "POINT"))) {
      cli::cli_abort(
        "{.arg coords} must hold points with a coordinate system set.",
        call = call
      )
    }
    lonlat <- sf::st_coordinates(sf::st_transform(coords, 4326))
    coords <- coords |>
      sf::st_drop_geometry() |>
      dplyr::mutate(longitude = lonlat[, "X"], latitude = lonlat[, "Y"])
  }

  coords <- coords |>
    dplyr::as_tibble() |>
    janitor::clean_names()

  coords <- purrr::reduce(names(COORD_ALIASES), .init = coords, \(df, name) {
    alias <- intersect(COORD_ALIASES[[name]], names(df))
    if (name %in% names(df) || length(alias) == 0) {
      return(df)
    }
    dplyr::rename(df, "{name}" := dplyr::all_of(alias[[1]]))
  })
  check_columns(coords, "location_code", arg = "coords", call = call)

  absent <- setdiff(names(COORD_ALIASES), names(coords))
  coords[absent] <- NA_real_

  coords |>
    dplyr::select(dplyr::all_of(names(COORD_ALIASES))) |>
    dplyr::distinct() |>
    dplyr::mutate(
      location_code = code_text(.data$location_code),
      dplyr::across(-"location_code", as_number)
    )
}

#' Read numbers, including those held as a factor
#' @noRd
as_number <- function(x) {
  as.numeric(if (is.factor(x)) as.character(x) else x)
}

#' @noRd
on_globe <- function(longitude, latitude) {
  dplyr::coalesce(abs(longitude) <= 180 & abs(latitude) <= 90, FALSE)
}

#' Fill missing longitudes and latitudes from eastings and northings
#' @noRd
to_lonlat <- function(coords, crs = NULL, call = rlang::caller_env()) {
  fallback <- if (is.null(crs)) NA_real_ else sf::st_crs(crs)$epsg
  if (!is.null(crs) && is.na(fallback)) {
    cli::cli_abort("{.arg crs} must be an EPSG code.", call = call)
  }

  coords <- coords |>
    dplyr::mutate(
      .has_lonlat = on_globe(.data$longitude, .data$latitude) &
        !(.data$longitude %in% 0 & .data$latitude %in% 0),
      .convert = !.data$.has_lonlat &
        dplyr::coalesce(.data$x_coord != 0 & .data$y_coord != 0, FALSE),
      longitude = dplyr::if_else(.data$.has_lonlat, .data$longitude, NA),
      latitude = dplyr::if_else(.data$.has_lonlat, .data$latitude, NA),
      epsg = dplyr::coalesce(.data$epsg, fallback)
    )

  # Another row may already place the location.
  placed <- coords$location_code[coords$.has_lonlat]
  coords$.convert <- coords$.convert & !coords$location_code %in% placed

  if (any(coords$.convert & is.na(coords$epsg))) {
    cli::cli_abort(
      c(
        "Eastings and northings need a coordinate system.",
        "i" = "Set {.arg crs}, e.g. {.code crs = mga_crs(56)}."
      ),
      call = call
    )
  }

  for (code in unique(coords$epsg[coords$.convert])) {
    rows <- which(coords$.convert & coords$epsg == code)
    lonlat <- coords[rows, ] |>
      sf::st_as_sf(coords = c("x_coord", "y_coord"), crs = code) |>
      sf::st_transform(4326) |>
      sf::st_coordinates()
    coords$longitude[rows] <- lonlat[, "X"]
    coords$latitude[rows] <- lonlat[, "Y"]
  }

  bad <- coords$.convert & !on_globe(coords$longitude, coords$latitude)
  if (any(bad)) {
    codes <- unique(coords$location_code[bad])
    cli::cli_warn(
      c(
        "{length(codes)} location{?s} ha{?s/ve} eastings and northings that do
         not fit their coordinate system: {.val {codes}}.",
        "i" = "Check {.arg crs} or the {.field geo_wkid} column."
      ),
      call = call
    )
    coords$longitude[bad] <- NA
    coords$latitude[bad] <- NA
  }

  dplyr::select(coords, "location_code", "longitude", "latitude")
}
