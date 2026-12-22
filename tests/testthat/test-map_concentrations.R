test_that("each location shows the maximum gRs reports", {
  data <- phosphorus()
  map <- map_concentrations(data)
  expect_s3_class(map, "maplibregl")

  expected <- data |>
    dplyr::filter(monitoring_round == max(monitoring_round)) |>
    dplyr::slice_max(concentration, by = location_code, with_ties = FALSE)
  points <- drawn(map)
  expect_setequal(points$location_code, expected$location_code)
  for (i in seq_len(nrow(expected))) {
    tooltip <- points$.tooltip[points$location_code == expected$location_code[i]]
    expect_match(tooltip, format(expected$concentration[i]), fixed = TRUE)
  }
})

test_that("a detection is shown over a higher LOR, and non-detects are hollow", {
  data <- data.frame(
    location_code = c("A", "A", "B"),
    chem_name = "Zinc",
    concentration = c(1, 5, 5),
    detect_flag = c("Y", "N", "N"),
    output_unit = "ug/L",
    monitoring_round = "R1",
    date = as.Date("2025-01-01"),
    latitude = c(-31, -31, -32),
    longitude = 151
  )
  points <- drawn(map_concentrations(data))
  points <- points[order(points$location_code), ]
  expect_equal(points$.tooltip, c("A: 1 ug/L", "B: &lt;5 ug/L"))
  expect_equal(points$.class[[2]], "Non-detect")
})

test_that("breaks set the classes and include their upper value", {
  classes <- concentration_classes(c(1, 2, 3, 9), rep(TRUE, 4), breaks = c(2, 5))
  expect_equal(as.integer(classes), c(2, 2, 3, 4))
  expect_equal(
    levels(concentration_classes(5, FALSE)),
    c("Non-detect", "Detected")
  )
})

test_that("round_col and round are passed to gRs", {
  data <- phosphorus()
  expect_match(
    legend_html(map_concentrations(data, round = "2023-05")),
    "2023-05"
  )
  expect_match(
    legend_html(map_concentrations(data, round_col = date)),
    "date: 2024-02-07"
  )
})

test_that("one analyte and one unit are required", {
  expect_error(map_concentrations(gRs::gRs_data), "One analyte")
  expect_error(map_concentrations(gRs::gRs_data, "Unobtainium"), "not found")
  mixed <- phosphorus()
  mixed$output_unit[1] <- "ug/L"
  expect_error(map_concentrations(mixed), "more than one unit")
})

test_that("results with and without a unit are not pooled", {
  data <- phosphorus()
  data$output_unit[1] <- NA
  expect_error(map_concentrations(data), "no unit")
  expect_error(
    map_trends(suppressMessages(gRs::mann_kendall_test(
      dplyr::bind_rows(
        phosphorus(),
        dplyr::mutate(phosphorus(), output_unit = NA)
      )
    ))),
    "no unit"
  )

  # a row with no result has nothing to compare
  data$concentration[1] <- NA
  expect_s3_class(map_concentrations(data), "maplibregl")
})
