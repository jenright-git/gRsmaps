both_fractions <- function() {
  total <- phosphorus()
  dissolved <- dplyr::mutate(
    total,
    fraction = "D",
    concentration = concentration * 10
  )
  dplyr::bind_rows(total, dissolved)
}

test_that("total and dissolved results are not pooled", {
  data <- both_fractions()
  expect_error(map_concentrations(data), "Total and dissolved")
  expect_error(
    map_trends(gRs::mann_kendall_test(data)),
    "before testing for trends"
  )

  dissolved <- dplyr::filter(data, fraction == "D")
  expect_match(legend_html(map_concentrations(dissolved)), "Dissolved, ")
  expect_match(
    legend_html(map_trends(gRs::mann_kendall_test(dissolved))),
    "Dissolved, "
  )
  expect_match(legend_html(map_concentrations(phosphorus())), "Total, ")
})

test_that("exceedance popups name dissolved results", {
  data <- dplyr::mutate(both_fractions(), criteria = 0)
  popups <- drawn(map_exceedances(data))$.popup
  expect_match(popups, ">Dissolved Phosphorus<", all = TRUE)
  expect_match(popups, ">Phosphorus<", all = TRUE)
})

test_that("esdat and EQuIS fraction codes are read", {
  data <- data.frame(
    fraction = c("F", "D", "T", "N", NA),
    chem_name = c("Dissolved Zinc", rep("Zinc", 4))
  )
  expect_equal(
    fraction_names(data),
    c("Dissolved", "Dissolved", "Total", NA, NA)
  )
  expect_equal(
    analyte_names(data),
    c("Dissolved Zinc", "Dissolved Zinc", "Zinc", "Zinc", "Zinc")
  )
  expect_null(one_fraction(data[c("chem_name")]))
})

test_that("dissolved results are not pooled with an unknown fraction", {
  data <- both_fractions()
  data$fraction[data$fraction != "D"] <- NA
  expect_error(map_concentrations(data), "unknown fraction")
  expect_error(map_trends(gRs::mann_kendall_test(data)), "unknown fraction")

  data$fraction[is.na(data$fraction)] <- "N"
  expect_error(map_concentrations(data), "unknown fraction")
})
