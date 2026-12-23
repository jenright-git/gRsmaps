test_that("trends are drawn as gRs::mann_kendall_test() found them", {
  trends <- gRs::mann_kendall_test(phosphorus())
  points <- drawn(map_trends(trends))
  expected <- rlang::set_names(trends$trend, trends$location_code)
  expect_equal(points$.class, unname(expected[points$location_code]))
})

test_that("coordinates can be supplied", {
  trends <- gRs::mann_kendall_test(phosphorus())
  trends$data <- NULL
  expect_error(map_trends(trends), "data")
  expect_warning(
    map <- map_trends(trends, coords = gRs::gRs_data),
    "cannot be checked"
  )
  expect_equal(nrow(drawn(map)), 8)
})

test_that("popups give the number of samples tested", {
  trends <- gRs::mann_kendall_test(phosphorus())
  points <- drawn(map_trends(trends))
  samples <- trends$n_samples[match(points$location_code, trends$location_code)]
  for (i in seq_along(samples)) {
    expect_match(
      points$.popup[[i]],
      paste0("Samples</td><td>", samples[[i]], "<")
    )
  }
})

test_that("popups give the S-statistic", {
  trends <- gRs::mann_kendall_test(phosphorus())
  points <- drawn(map_trends(trends))
  s <- trends$S_statistic[match(points$location_code, trends$location_code)]
  for (i in seq_along(s)) {
    expect_match(
      points$.popup[[i]],
      paste0("S-statistic</td><td>", s[[i]], "<"),
      fixed = TRUE
    )
  }
})
