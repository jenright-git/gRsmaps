class_of <- function(map) {
  points <- drawn(map)
  rlang::set_names(points$.class, points$location_code)
}

test_that("exceeding locations match gRs::exceedance_summary()", {
  data <- phosphorus(criteria = 0.02)
  classes <- class_of(map_exceedances(data))
  exceeded <- gRs::exceedance_summary(data, quiet = TRUE)
  expect_setequal(
    names(classes)[classes == "Exceeds guideline"],
    unique(exceeded$location_code)
  )
})

test_that("each status is told apart", {
  data <- data.frame(
    location_code = c("A", "B", "C", "D", "E"),
    chem_name = c("Zinc", "Zinc", "Zinc", "Iron", "Zinc"),
    concentration = c(10, 10, 1, 10, 10),
    detect_flag = c("Y", "N", "Y", "Y", "Y"),
    output_unit = "ug/L",
    monitoring_round = c("R2", "R2", "R2", "R2", "R1"),
    date = as.Date("2025-01-01") + c(90, 90, 90, 90, 0),
    criteria = c(5, 5, 5, NA, 5),
    latitude = -31:-35,
    longitude = 151
  )
  expected <- c(
    A = "Exceeds guideline",
    B = "LOR above guideline",
    C = "Within guideline",
    D = "No guideline",
    E = "No results"
  )
  map <- map_exceedances(data)
  expect_equal(class_of(map)[names(expected)], expected)
  points <- drawn(map)
  expect_match(points$.popup[points$location_code == "B"], "&lt;10 ug/L")

  # a guideline set joined under another name
  renamed <- dplyr::rename(data, criteria_99 = criteria)
  expect_equal(
    class_of(map_exceedances(renamed, criteria_col = criteria_99)),
    class_of(map)
  )
  expect_error(map_exceedances(renamed), "criteria")
})

test_that("gRs::join_action_levels() verdicts are followed", {
  data <- phosphorus(criteria = 0.02)
  data$exceedance <- FALSE
  data$lor_above_criteria <- FALSE
  expect_true(all(class_of(map_exceedances(data)) == "Within guideline"))
})

test_that("stacked guideline sets must be chosen between", {
  data <- phosphorus(criteria = 0.02)
  stacked <- rbind(
    dplyr::mutate(data, criteria_set = "a"),
    dplyr::mutate(data, criteria_set = "b")
  )
  expect_error(map_exceedances(stacked), "more than one guideline set")
})

test_that("a guideline joined by gRs::join_action_levels() is mapped", {
  guideline <- data.frame(
    chem_name = "Phosphorus",
    chem_code = NA_character_,
    criteria = 20,
    criteria_unit = "ug/L",
    criteria_basis = NA_character_,
    criteria_name = "Made up",
    matrix_code = NA_character_,
    total = NA,
    filtered = NA,
    leached = NA
  )
  data <- suppressWarnings(
    gRs::join_action_levels(phosphorus(), guideline, quiet = TRUE)
  )
  classes <- class_of(map_exceedances(data))
  exceeded <- gRs::exceedance_summary(data, quiet = TRUE)
  expect_gt(nrow(exceeded), 0)
  expect_setequal(
    names(classes)[classes == "Exceeds guideline"],
    exceeded$location_code
  )
})
