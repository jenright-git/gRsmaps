test_that("coordinates carried on gRs data are used", {
  points <- location_points(gRs::gRs_data)
  expect_s3_class(points, "sf")
  expect_equal(nrow(points), 8)
  expect_equal(sf::st_crs(points)$epsg, 4326L)
})

test_that("eastings and northings are converted, but never guessed", {
  xy <- dplyr::select(gRs::gRs_data, -latitude, -longitude)
  expect_error(location_points(xy), "coordinate system")

  points <- location_points(xy, crs = mga_crs(56))
  expected <- xy |>
    dplyr::distinct(location_code, x_coord, y_coord) |>
    sf::st_as_sf(coords = c("x_coord", "y_coord"), crs = 7856) |>
    sf::st_transform(4326)
  expect_equal(points$location_code, expected$location_code)
  expect_equal(sf::st_coordinates(points), sf::st_coordinates(expected))
})

test_that("esdat, EQuIS and sf coordinate tables are understood", {
  data <- data.frame(location_code = c("A", "B"))
  esdat <- data.frame(
    Location_Code = c("A", "B", "C"),
    Latitude = -31:-33,
    Longitude = 151:153
  )
  equis <- data.frame(
    code = c("A", "B"),
    geo_x = c(151, 500000),
    geo_y = c(-31, 6500000),
    geo_wkid = c(4326, 7856)
  )
  from_sf <- sf::st_as_sf(
    esdat,
    coords = c("Longitude", "Latitude"),
    crs = 4326
  )

  expect_equal(location_points(data, esdat)$location_code, c("A", "B"))
  expect_equal(
    unname(sf::st_coordinates(location_points(data, equis))[, "X"]),
    c(151, 153)
  )
  expect_equal(
    sf::st_coordinates(location_points(data, from_sf)),
    sf::st_coordinates(location_points(data, esdat))
  )
})

test_that("missing and conflicting coordinates are reported", {
  data <- data.frame(location_code = c("A", "B"))
  one <- data.frame(location_code = "A", latitude = -31, longitude = 151)
  two <- data.frame(location_code = "A", latitude = -32, longitude = 151)

  expect_warning(points <- location_points(data, one), "without coordinates")
  expect_equal(points$location_code, "A")
  expect_warning(
    location_points(data[1, , drop = FALSE], rbind(one, two)),
    "more than one set"
  )
  expect_error(
    location_points(data["B" == data$location_code, , drop = FALSE], one),
    "No location"
  )
})

test_that("mga_crs() gives EPSG codes", {
  expect_equal(mga_crs(56), 7856L)
  expect_equal(mga_crs(55, "GDA94"), 28355L)
  expect_error(mga_crs(12), "zone")
})

test_that("location codes held as numbers are matched as text", {
  expect_equal(
    code_text(c(101, 1.5, 100000, NA)),
    c("101", "1.5", "100000", NA)
  )
  expect_equal(code_text(100000L), "100000")

  data <- phosphorus(criteria = 0.02)
  data$location_code <- as.numeric(sub("LOC_", "", data$location_code))
  codes <- as.character(1:8)
  expect_setequal(drawn(map_locations(data))$location_code, codes)
  expect_setequal(drawn(map_concentrations(data))$location_code, codes)
  expect_setequal(drawn(map_exceedances(data))$location_code, codes)
  trends <- gRs::mann_kendall_test(data)
  expect_setequal(drawn(map_trends(trends))$location_code, codes)
})

test_that("coordinates held as factors are read by their labels", {
  data <- data.frame(
    location_code = "A",
    latitude = factor("-31"),
    longitude = factor("151")
  )
  expect_equal(
    unname(sf::st_coordinates(location_points(data))[1, ]),
    c(151, -31)
  )
})

test_that("eastings that do not fit their coordinate system are dropped", {
  data <- data.frame(
    location_code = c("A", "B"),
    x_coord = c(300000, 151),
    y_coord = c(6500000, -31)
  )
  expect_warning(
    expect_warning(points <- location_points(data, crs = 4326), "do not fit"),
    "without coordinates"
  )
  expect_equal(points$location_code, "B")
})
