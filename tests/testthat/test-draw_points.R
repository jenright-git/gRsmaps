test_that("clicking the legend filters points and labels by class", {
  map <- map_concentrations(phosphorus(), breaks = c(0.015, 0.018))
  filter <- map$x$legend_interactivity[[1]]
  expect_equal(filter$type, "categorical")
  expect_equal(filter$layerId, c("locations", "location-labels"))
  expect_equal(filter$filterColumn, ".class")
  # the classes as they are in the data, not as escaped for display
  expect_setequal(unlist(filter$filterValues), drawn(map)$.class)
  expect_match(map$jsHooks$render[[1]]$code, "dblclick")

  unlabelled <- map_concentrations(phosphorus(), labels = FALSE)
  expect_equal(unlabelled$x$legend_interactivity[[1]]$layerId, "locations")
})

test_that("a legend of one class has nothing to filter", {
  map <- map_locations(phosphorus(), colour_col = monitoring_zone)
  expect_match(legend_html(map), "River")
  expect_null(map$x$legend_interactivity)
})

test_that("every legend can be moved", {
  movable <- \(map) lengths(regmatches(
    legend_html(map),
    gregexpr('data-draggable="true"', legend_html(map), fixed = TRUE)
  ))
  expect_equal(movable(map_concentrations(phosphorus())), 1)
  # the colour and point size legends
  both <- map_concentrations(phosphorus(), radius = c(5, 18), continuous = TRUE)
  expect_equal(movable(both), 2)
})
