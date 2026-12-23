callout_options <- function(map) {
  hook <- purrr::detect(map$jsHooks$render, \(x) identical(x$code, CALLOUTS))
  hook$data
}

test_that("callouts can be added to every map", {
  maps <- list(
    map_locations(gRs::gRs_data),
    map_concentrations(phosphorus()),
    map_exceedances(phosphorus(criteria = 0.02)),
    map_trends(gRs::mann_kendall_test(phosphorus())),
    map_timeslider(phosphorus())
  )
  for (map in maps) {
    labelled <- callouts(map)
    expect_setequal(
      unlist(callout_options(labelled)$locations),
      drawn(map)$location_code
    )
    expect_equal(labelled$x, map$x)
  }
})

test_that("locations and positions can be chosen", {
  options <- map_locations(gRs::gRs_data) |>
    callouts("LOC_03", positions = list("LOC_03" = c(-80, 60))) |>
    callout_options()
  expect_equal(options$locations, list("LOC_03"))
  expect_equal(options$positions, list(LOC_03 = list(-80, 60)))

  numbered <- gRs::gRs_data |>
    dplyr::mutate(location_code = as.numeric(sub("LOC_", "", location_code)))
  options <- callout_options(callouts(map_locations(numbered), 3))
  expect_equal(options$locations, list("3"))
})

test_that("callouts can start hidden", {
  map <- map_locations(gRs::gRs_data)
  hidden <- callouts(map, positions = list("LOC_03" = c(-80, 60)), hidden = TRUE)
  expect_equal(callout_options(hidden)$locations, list())
  expect_equal(callout_options(hidden)$positions, list(LOC_03 = list(-80, 60)))
})

test_that("callouts of popups replace the popups", {
  layer <- \(map) purrr::detect(map$x$layers, \(x) x$id == "locations")
  map <- map_trends(gRs::mann_kendall_test(phosphorus()))
  expect_equal(layer(map)$popup, ".popup")
  expect_equal(layer(callouts(map))$popup, ".popup")
  expect_null(layer(callouts(map, content = "chart"))$popup)

  popups <- callouts(map, character(), content = "popup")
  expect_null(layer(popups)$popup)
  expect_equal(layer(popups)$tooltip, ".tooltip")
  expect_equal(drawn(popups), drawn(map))
  expect_equal(callout_options(popups)$content, "popup")
  expect_equal(callout_options(popups)$locations, list())
})

test_that("bad arguments are errors", {
  map <- map_locations(gRs::gRs_data)
  expect_snapshot(error = TRUE, {
    callouts(gRs::gRs_data)
    callouts(mapgl::maplibre())
    callouts(map, c("LOC_01", "LOC_99"))
    callouts(map, content = "table")
    callouts(map, content = "chart")
    callouts(map, positions = list("LOC_99" = c(10, 10)))
    callouts(map, positions = list("LOC_01" = 10))
    callouts(map, positions = list(c(10, 10)))
    callouts(map, positions = c("LOC_01" = 10))
    callouts(map, hidden = "yes")
    callouts(map, "LOC_01", hidden = TRUE)
  })
})

test_that("figures keep the callouts chosen", {
  skip_if_no_browser()
  figure <- function(map) {
    path <- withr::local_tempfile(fileext = ".png")
    map_to_figure(map, path, dpi = 96)
    png::readPNG(path)
  }
  map <- map_concentrations(phosphorus(), labels = FALSE)
  at <- \(...) figure(callouts(
    map,
    "LOC_05",
    positions = list("LOC_05" = c(...))
  ))
  # rows and columns that differ from the map without a callout
  plain <- figure(map)
  changed <- \(image, by) mean(which(apply(image != plain, by, any)))
  right <- at(100, 0)
  above <- at(0, 60)
  expect_gt(changed(right, 2), changed(above, 2))
  expect_lt(changed(above, 1), changed(right, 1))
})
