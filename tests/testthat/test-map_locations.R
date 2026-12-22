test_that("locations are mapped, with a legend only when coloured", {
  plain <- map_locations(gRs::gRs_data)
  expect_equal(nrow(drawn(plain)), 8)
  expect_null(plain$x$legend_html)

  zones <- map_locations(gRs::gRs_data, colour_col = monitoring_zone)
  expect_match(legend_html(zones), "River")
  expect_match(
    legend_html(map_locations(gRs::gRs_data, colour_col = "monitoring_zone")),
    "River"
  )
})

test_that("too many colours is an error", {
  data <- data.frame(
    location_code = letters[1:9],
    latitude = -31,
    longitude = 151 + 1:9 / 10
  )
  expect_error(map_locations(data, colour_col = location_code), "9 values")
})

test_that("text from the data is escaped", {
  data <- data.frame(location_code = "<b>", latitude = -31, longitude = 151)
  points <- drawn(map_locations(data))
  expect_equal(points$.tooltip, "&lt;b&gt;")
  expect_no_match(points$.popup, "<b>", fixed = TRUE)
})

test_that("legend labels from the data are escaped", {
  data <- data.frame(
    location_code = "A",
    zone = "<img src=x>",
    latitude = -31,
    longitude = 151
  )
  legend <- legend_html(map_locations(data, colour_col = zone))
  expect_match(legend, "&lt;img src=x&gt;", fixed = TRUE)
  expect_no_match(legend, "<img", fixed = TRUE)
})

test_that("the default view can be replaced", {
  view <- function(...) map_locations(gRs::gRs_data, ...)$x
  bounds <- c(150, -34, 152, -32)
  expect_length(view()$additional_params$bounds, 4)
  expect_equal(view(bounds = bounds)$additional_params$bounds, bounds)

  centred <- view(center = c(151, -33), zoom = 5)
  expect_null(centred$additional_params$bounds)
  expect_equal(centred$zoom, 5)
})
