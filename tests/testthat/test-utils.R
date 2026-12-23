test_that("an unknown argument is an error in every map", {
  trends <- gRs::mann_kendall_test(phosphorus())
  expect_error(map_locations(gRs::gRs_data, wrong = 1), "Unknown argument")
  expect_error(map_concentrations(phosphorus(), wrong = 1), "Unknown argument")
  expect_error(map_exceedances(phosphorus(0.02), wrong = 1), "Unknown argument")
  expect_error(map_trends(trends, wrong = 1), "Unknown argument")
})

test_that("a misspelt argument is given a suggestion", {
  expect_error(map_concentrations(phosphorus(), continous = TRUE), "`continuous`")
  expect_error(map_locations(gRs::gRs_data, colors = "red"), "`colours`")
  expect_error(map_locations(gRs::gRs_data, maxzoom = 12), "`maxZoom`")
})

test_that("an unnamed argument is an error", {
  check <- \(...) check_map_options(...)
  expect_error(check(1), "must be named")
})

test_that("map options are still passed on", {
  map <- map_locations(gRs::gRs_data, maxZoom = 12, pitch = 30, height = 300)
  expect_equal(map$x$additional_params$maxZoom, 12)
  expect_equal(map$x$pitch, 30)
  expect_equal(map$height, 300)
})
