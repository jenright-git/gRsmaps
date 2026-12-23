# A is always sampled, B misses R2, and C is only ever tested for lead
rounds <- function() {
  data.frame(
    location_code = c("A", "B", "A", "A", "B", "C"),
    chem_name = c(rep("Zinc", 5), "Lead"),
    concentration = c(1, 10, 20, 400, 50, 7),
    detect_flag = c("Y", "Y", "Y", "Y", "N", "Y"),
    output_unit = "ug/L",
    monitoring_round = c("R1", "R1", "R2", "R10", "R10", "R10"),
    date = as.Date(c(
      "2024-01-01", "2024-01-02", "2024-02-01",
      "2024-10-01", "2024-10-01", "2024-10-01"
    )),
    latitude = c(-31, -32, -31, -31, -32, -33),
    longitude = 151
  )
}

slider <- function(map) map$x$slider_control

at_step <- function(map, step) {
  drawn(map) |>
    dplyr::filter(.step == step) |>
    dplyr::arrange(location_code)
}

test_that("each step matches the map of its round", {
  data <- phosphorus()
  map <- map_timeslider(data, breaks = c(0.01, 0.025))
  expect_s3_class(map, "maplibregl")

  labels <- unlist(slider(map)$labels)
  expect_equal(labels, sort(unique(data$monitoring_round)))
  shared <- c("location_code", ".class", ".colour", ".tooltip", "concentration")
  for (step in seq_along(labels)) {
    single <- map_concentrations(
      data,
      round = labels[[step]],
      breaks = c(0.01, 0.025)
    )
    expect_equal(
      at_step(map, step)[shared],
      dplyr::arrange(drawn(single), location_code)[shared]
    )
  }
})

test_that("the slider filters the points and their labels", {
  map <- map_timeslider(rounds(), "Zinc", animation_duration = 500)
  expect_equal(slider(map)$layers, list("locations", "location-labels"))
  expect_equal(slider(map)$property, ".step")
  expect_equal(slider(map)$title, "monitoring round")
  expect_equal(slider(map)$animation_duration, 500)

  unlabelled <- map_timeslider(rounds(), "Zinc", labels = FALSE)
  expect_equal(slider(unlabelled)$layers, list("locations"))
})

test_that("rounds run in date order, with unpadded names", {
  map <- map_timeslider(rounds(), "Zinc")
  expect_equal(slider(map)$labels, list("R1", "R2", "R10"))

  by_date <- map_timeslider(rounds(), "Zinc", round_col = date)
  expect_equal(slider(by_date)$labels[[1]], "2024-01-01")
  expect_length(slider(by_date)$labels, 4)
})

test_that("rounds without a date are placed by name with a warning", {
  data <- rounds()
  data$date[data$monitoring_round == "R2"] <- NA
  expect_warning(map <- map_timeslider(data, "Zinc"), "no sampling date")
  expect_equal(slider(map)$labels, list("R2", "R1", "R10"))

  data$date <- NULL
  expect_warning(map <- map_timeslider(data, "Zinc"), "no sampling date")
  expect_equal(slider(map)$labels, list("R1", "R10", "R2"))
})

test_that("unsampled locations are shown at each step unless turned off", {
  map <- map_timeslider(rounds(), "Zinc")
  expect_equal(nrow(drawn(map)), 9)
  second <- at_step(map, 2)
  expect_equal(second$location_code, c("A", "B", "C"))
  expect_equal(second$.class[2:3], rep("No results", 2))
  expect_match(second$.popup, ">Round<.*>R2<", all = TRUE)

  hidden <- map_timeslider(rounds(), "Zinc", show_no_results = FALSE)
  expect_equal(at_step(hidden, 2)$location_code, "A")
  expect_no_match(legend_html(hidden), "No results")
})

test_that("one scale is shared by every round", {
  map <- map_timeslider(
    rounds(),
    "Zinc",
    radius = c(5, 15),
    continuous = TRUE,
    log_scale = FALSE
  )
  layer <- purrr::detect(map$x$layers, \(x) x$id == "locations")
  expect_equal(
    layer$paint[["circle-radius"]],
    mapgl::interpolate(".size", values = c(1, 400), stops = c(5, 15))
  )
  expect_equal(at_step(map, 1)$.size, c(1, 10, 1))
  expect_match(legend_html(map), ">1<.*>200<.*>400<")
})

test_that("a column called step does not change the rounds", {
  data <- dplyr::mutate(rounds(), step = 1)
  expect_equal(
    drawn(map_timeslider(data, "Zinc")),
    drawn(map_timeslider(rounds(), "Zinc"))
  )
})

test_that("the legend is titled without a fraction", {
  expect_no_match(legend_html(map_timeslider(rounds(), "Zinc")), "<small></small>")
  expect_match(legend_html(map_timeslider(phosphorus())), "<small>Total</small>")
})

test_that("results that cannot be mapped together or over time are errors", {
  expect_snapshot(error = TRUE, {
    map_timeslider(rounds())
    map_timeslider(rounds(), "Lead")
    map_timeslider(dplyr::mutate(rounds(), concentration = NA_real_), "Zinc")
    map_timeslider(rounds(), "Zinc", breaks = 5, continuous = TRUE)
    map_timeslider(rounds(), "Zinc", radius = 1:3)
  })
  mixed <- dplyr::mutate(phosphorus(), fraction = rep_len(c("T", "D"), dplyr::n()))
  expect_error(map_timeslider(mixed), "Total and dissolved")
})
