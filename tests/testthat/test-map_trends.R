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

test_that("popups chart the results tested at the location", {
  trends <- gRs::mann_kendall_test(phosphorus())
  points <- drawn(map_trends(trends))
  for (i in seq_len(nrow(points))) {
    popup <- points$.popup[[i]]
    expect_match(popup, paste("Phosphorus at", points$location_code[[i]]))
    tested <- trends$data[[match(points$location_code[[i]], trends$location_code)]]
    drawn_points <- gregexpr("class='grs-point'", popup)[[1]]
    expect_length(drawn_points, nrow(tested))
  }

  plain <- drawn(map_trends(trends, chart = FALSE))
  expect_no_match(plain$.popup, "<svg")
  expect_match(plain$.popup, "Kendall", all = TRUE)
})

test_that("the legend shows every trend, in its colour", {
  trends <- gRs::mann_kendall_test(phosphorus())
  one <- dplyr::filter(trends, trend == "Increasing")
  legend <- legend_html(map_trends(one, colours = c(Stable = "#123456")))
  palette <- trend_palette(c(Stable = "#123456"))[1:6]
  for (i in seq_along(palette)) {
    expect_match(legend, paste0(">", names(palette)[[i]], "<"), fixed = TRUE)
    expect_match(legend, palette[[i]], fixed = TRUE)
  }
  expect_no_match(legend, "Not calculated")

  one$trend <- NA
  expect_match(legend_html(map_trends(one)), "Not calculated")
})
