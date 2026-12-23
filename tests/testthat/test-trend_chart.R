series <- function(concentration = c(1, 4, 2), detect_flag = "Y", ...) {
  dplyr::tibble(
    date = as.Date("2024-01-01") + 30 * (seq_along(concentration) - 1),
    concentration = concentration,
    detect_flag = detect_flag,
    ...
  )
}

circles <- function(chart, attribute) {
  shown <- regmatches(chart, gregexpr("<circle[^>]*stroke=[^>]*>", chart))[[1]]
  sub(paste0(".* ", attribute, "='([^']*)'.*"), "\\1", shown)
}

test_that("points are placed by date and concentration", {
  data <- series()
  data$date <- as.Date("2024-01-01") + c(0, 10, 40)
  chart <- trend_chart(data, "ug/L", "Zinc at A")
  x <- as.numeric(circles(chart, "cx"))
  y <- as.numeric(circles(chart, "cy"))
  expect_equal((x[[2]] - x[[1]]) / (x[[3]] - x[[1]]), 0.25, tolerance = 0.01)
  expect_equal((y[[1]] - y[[3]]) / (y[[1]] - y[[2]]), 1 / 3, tolerance = 0.01)

  shuffled <- trend_chart(data[c(3, 1, 2), ], "ug/L", "Zinc at A")
  expect_equal(shuffled, chart)
})

test_that("non-detects are hollow and reported with a <", {
  chart <- trend_chart(series(detect_flag = c("Y", "N", "Y")), "ug/L", "Zinc")
  expect_equal(circles(chart, "fill"), c(CHART_COLOUR, "#ffffff", CHART_COLOUR))
  expect_match(chart, ": &lt;4 ug/L</text>", fixed = TRUE)
  expect_match(chart, "Hollow points are non-detects")
  expect_no_match(trend_chart(series(), "ug/L", "Zinc"), "Hollow")
})

test_that("results without a date are counted, not drawn", {
  data <- series(c(1, 4, 2, 3))
  data$date[[2]] <- NA
  chart <- trend_chart(data, "ug/L", "Zinc")
  expect_length(circles(chart, "cx"), 3)
  expect_match(chart, "Results without a date, not shown: 1")
})

test_that("there is no chart without two dated results", {
  expect_null(trend_chart(series(1), "ug/L", "Zinc"))
  expect_null(trend_chart(dplyr::select(series(), -date), "ug/L", "Zinc"))
  expect_null(trend_chart(dplyr::rename(series(), x = concentration), "", ""))
  text_dates <- dplyr::mutate(series(), date = as.character(date))
  expect_null(trend_chart(text_dates, "ug/L", "Zinc"))
})

test_that("the axis starts at zero unless that flattens the results", {
  expect_equal(min(chart_ticks(c(0.01, 0.05))), 0)
  expect_gt(min(chart_ticks(c(7, 7.4))), 6)
  expect_lt(min(chart_ticks(c(-120, 50))), -119)
  for (flat in c(0, 5, -5)) {
    ticks <- chart_ticks(c(flat, flat))
    expect_gt(diff(range(ticks)), 0)
    expect_lte(min(ticks), flat)
    expect_gte(max(ticks), flat)
  }
})

test_that("text is escaped", {
  chart <- trend_chart(series(), "<b>", "Zinc at 'A'")
  expect_no_match(chart, "<b>", fixed = TRUE)
  expect_match(chart, "aria-label='Zinc at &#39;A&#39;'", fixed = TRUE)
})
