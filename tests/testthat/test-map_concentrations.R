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

zinc <- function(concentration, detect_flag = "Y") {
  data.frame(
    location_code = LETTERS[seq_along(concentration)],
    chem_name = "Zinc",
    concentration = concentration,
    detect_flag = detect_flag,
    output_unit = "ug/L",
    monitoring_round = "R1",
    date = as.Date("2025-01-01"),
    latitude = -31 - seq_along(concentration) / 10,
    longitude = 151
  )
}

paint <- function(map, property) {
  layer <- purrr::detect(map$x$layers, \(x) x$id == "locations")
  layer$paint[[property]]
}

test_that("two radii size the points by concentration", {
  map <- map_concentrations(zinc(c(1, 10, 100)), radius = c(5, 15))
  expect_equal(
    paint(map, "circle-radius"),
    mapgl::interpolate(".size", values = c(0, 2), stops = c(5, 15))
  )
  points <- dplyr::arrange(drawn(map), location_code)
  expect_equal(points$.size, c(0, 1, 2))
  expect_match(legend_html(map), "Point size")
  expect_match(legend_html(map), "log scale")
  # the middle of the log scale is the middle size
  expect_match(legend_html(map), "width: 20px.*10 ug/L")

  plain <- map_concentrations(zinc(c(1, 10, 100)), radius = 7)
  expect_equal(paint(plain, "circle-radius"), 7)
  expect_no_match(legend_html(plain), "Point size")
})

test_that("small points are drawn over large ones", {
  points <- map_concentrations(zinc(c(1, 10, 100)), radius = c(5, 15)) |>
    drawn() |>
    dplyr::arrange(location_code)
  expect_equal(points$.order, c(0, -1, -2))
})

test_that("non-detects are not sized or coloured by their LOR", {
  data <- zinc(c(1, 10, 1000), detect_flag = c("Y", "Y", "N"))
  map <- map_concentrations(data, radius = c(5, 15), continuous = TRUE)
  points <- dplyr::arrange(drawn(map), location_code)
  expect_equal(points$.value, c(0, 1, NA))
  expect_equal(points$.size, c(0, 1, 0))
  expect_equal(paint(map, "circle-color")[[1]], "case")
  expect_equal(paint(map, "circle-color")[[3]], HOLLOW_COLOUR)
  expect_match(legend_html(map), "Non-detect")
})

test_that("continuous colours are interpolated from low to high", {
  map <- map_concentrations(
    zinc(c(1, 10, 100)),
    continuous = TRUE,
    colours = c("yellow", "red")
  )
  expect_equal(
    paint(map, "circle-color"),
    mapgl::interpolate(
      ".value",
      values = c(0, 2),
      stops = c("#FFFF00", "#FF0000"),
      na_color = HOLLOW_COLOUR
    )
  )
  legend <- legend_html(map)
  expect_match(legend, "linear-gradient(to right, #FFFF00, #FF0000)", fixed = TRUE)
  expect_match(legend, ">1<.*>10<.*>100<")
  expect_match(legend, "log scale")
  expect_no_match(legend, "Non-detect")
})

test_that("the scale can be linear", {
  linear <- concentration_scale(c(0, 5, 10), rep(TRUE, 3), log_scale = FALSE)
  expect_equal(linear$limits, c(0, 10))
  expect_equal(linear$labels, c("0", "5", "10"))
  expect_error(
    map_concentrations(zinc(c(0, 5)), continuous = TRUE),
    "log_scale = FALSE"
  )
  # nothing is scaled, so zero is no problem
  expect_s3_class(map_concentrations(zinc(c(0, 5))), "maplibregl")
})

test_that("one detection or none can still be mapped", {
  for (flag in c("Y", "N")) {
    map <- map_concentrations(
      zinc(5, flag),
      radius = c(5, 15),
      continuous = TRUE
    )
    expect_equal(nrow(drawn(map)), 1)
    stops <- paint(map, "circle-radius")
    expect_gt(stops[[6]], stops[[4]])
  }
  expect_equal(drawn(map_concentrations(zinc(5), radius = c(5, 15)))$.size, log10(5))
})

test_that("unusable combinations are errors", {
  data <- zinc(c(1, 10))
  expect_error(
    map_concentrations(data, breaks = 5, continuous = TRUE),
    "cannot be used"
  )
  expect_error(map_concentrations(data, radius = c(1, 2, 3)), "single number")
  expect_error(map_locations(data, radius = c(5, 15)), "single number")
})

test_that("locations with no result in the round are shown when asked", {
  data <- dplyr::bind_rows(
    zinc(c(1, 10, 100), c("Y", "Y", "N")),
    # sampled earlier, and sampled for something else
    dplyr::mutate(
      zinc(1:4)[4, ],
      monitoring_round = "R0",
      date = as.Date("2024-01-01")
    ),
    dplyr::mutate(zinc(1:5)[5, ], chem_name = "Lead")
  )
  absent <- \(...) {
    map <- map_concentrations(data, "Zinc", show_no_results = TRUE, ...)
    points <- drawn(map)
    expect_setequal(points$location_code, LETTERS[1:5])
    points <- points[points$.class == "No results", ]
    expect_setequal(points$location_code, c("D", "E"))
    expect_setequal(points$.tooltip, c("D: No results", "E: No results"))
    expect_match(legend_html(map), "Non-detect.*No results")
    list(map = map, points = points)
  }

  classed <- absent()
  expect_equal(unique(classed$points$.colour), NO_RESULTS_COLOUR)

  scaled <- absent(radius = c(5, 15), continuous = TRUE)
  expect_equal(scaled$points$.size, c(0, 0))
  colour <- paint(scaled$map, "circle-color")
  expect_equal(colour[[2]], list("==", list("get", ".class"), "No results"))
  expect_equal(colour[[3]], NO_RESULTS_COLOUR)

  recoloured <- absent(colours = c("No results" = "black"))
  expect_equal(unique(recoloured$points$.colour), "#000000")

  hidden <- map_concentrations(data, "Zinc")
  expect_setequal(drawn(hidden)$location_code, LETTERS[1:3])
  expect_no_match(legend_html(hidden), "No results")
})

test_that("showing no results changes nothing where every location has one", {
  shown <- map_concentrations(phosphorus(), show_no_results = TRUE)
  hidden <- map_concentrations(phosphorus())
  expect_equal(
    dplyr::arrange(drawn(shown), location_code),
    dplyr::arrange(drawn(hidden), location_code)
  )
  expect_no_match(legend_html(shown), "No results")
})
