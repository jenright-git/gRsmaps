test_that("the arrow is added without the class that figures leave out", {
  map <- north_arrow(map_locations(gRs::gRs_data), "bottom-right", size = 60)
  control <- map$x$custom_controls$north_arrow

  expect_equal(control$position, "bottom-right")
  expect_match(control$html, "height='60'")
  expect_no_match(control$className, "maplibregl-ctrl-group")
})

test_that("the arrow can be added to every map", {
  maps <- list(
    map_concentrations(phosphorus()),
    map_exceedances(phosphorus(criteria = 0.02)),
    map_trends(gRs::mann_kendall_test(phosphorus())),
    map_timeslider(phosphorus())
  )
  for (map in maps) {
    arrow <- north_arrow(map)
    expect_named(arrow$x$custom_controls, "north_arrow")
    expect_equal(drawn(arrow), drawn(map))
  }
})

test_that("bad arguments are errors", {
  map <- map_locations(gRs::gRs_data)
  expect_snapshot(error = TRUE, {
    north_arrow(gRs::gRs_data)
    north_arrow(map, "middle")
    north_arrow(map, size = -1)
  })
})
