test_that("the default colours are unchanged", {
  expect_equal(trend_palette()[["Increasing"]], "#c51b7d")
  expect_equal(exceedance_palette()[["Within guideline"]], "#257de0")
  expect_equal(
    concentration_palette(c(NON_DETECT, "low", "mid", "high")),
    c("Non-detect" = "#ffffff", low = "#84b9f3", mid = "#257de0",
      high = "#0e3d7e")
  )
  expect_equal(location_palette(c("a", "b")), c(a = "#257de0", b = "#f47230"))
})

test_that("palettes are found by name, whatever the case", {
  for (name in c("Set 1", "set1", "viridis", "RdBu", "Magenta")) {
    expect_equal(is_palette(name), TRUE)
  }
  for (colour in list("red", "magenta", "#ff0000", c("red", "blue"), NULL)) {
    expect_equal(is_palette(colour), FALSE)
  }
  expect_equal(palette_colours("set1", 2), c("#E41A1C", "#377EB8"))
})

test_that("no blended palette gives near-white shades", {
  fixed <- palette_key(grDevices::palette.pals())
  blended <- purrr::discard(grDevices::hcl.pals(), \(x) palette_key(x) %in% fixed)
  lightest <- purrr::map_dbl(blended, \(name) {
    max(lightness(palette_colours(name, 5)))
  })
  expect_lte(max(lightest), 0.9)
})

test_that("a palette with too few colours is an error", {
  expect_error(
    location_palette(letters[1:10], "Set 1"),
    "has 9 colours, but 10 are"
  )
})

test_that("colours are read as hex codes, keeping transparency", {
  expect_equal(as_colours(c(a = "grey50", b = "#abc")),
               c(a = "#7F7F7F", b = "#AABBCC"))
  expect_equal(as_colours("#11223344"), "#11223344")
  expect_equal(as_colours(list(a = "red")), c(a = "#FF0000"))
  expect_error(as_colours(c("red", "nope")), "nope")
  expect_error(as_colours(NA_character_), "Not a colour")
  expect_error(as_colours(1:3), "palette name or a vector")
})

test_that("named colours set only the classes named", {
  expected <- trend_palette()
  expected[["Stable"]] <- "#000000"
  expect_equal(trend_palette(c(Stable = "black")), expected)
  expect_error(trend_palette(c(Rising = "red")), "Rising")
  expect_equal(
    concentration_palette(c(NON_DETECT, "low"), c("Non-detect" = "red"))[[1]],
    "#FF0000"
  )
})

test_that("unnamed colours must match the classes", {
  six <- c("#000001", "#000002", "#000003", "#000004", "#000005", "#000006")
  expect_equal(unname(trend_palette(six)), c(six, HOLLOW_COLOUR))
  expect_error(trend_palette(six[1:5]), "must hold 6")
  expect_error(exceedance_palette(six), "must hold 4")
  expect_error(location_palette(c("a", "b"), "red"), "not enough colours")
})

test_that("a palette leaves the neutral classes alone", {
  neutral <- c("No Significant Trend", "Stable", "Not calculated")
  expect_equal(trend_palette("RdBu")[neutral], trend_palette()[neutral])
  neutral <- c("No guideline", "No results")
  expect_equal(
    exceedance_palette("RdYlGn")[neutral],
    exceedance_palette()[neutral]
  )
})

test_that("higher concentrations are the darker end of a palette", {
  classes <- c(NON_DETECT, "low", "mid", "high")
  for (name in c("Blues", "YlOrRd", "viridis")) {
    shades <- lightness(concentration_palette(classes, name)[-1])
    expect_equal(shades, sort(shades, decreasing = TRUE))
  }
})

test_that("concentration colours are used in the order given", {
  classes <- c(NON_DETECT, "low", "mid", "high")
  expect_equal(
    unname(concentration_palette(classes, c("black", "white"))[-1]),
    c("#000000", "#7F7F7F", "#FFFFFF")
  )
  expect_error(concentration_palette(classes, "red"), "at least two")
  expect_equal(
    concentration_palette(c(NON_DETECT, "Detected"), "red")[["Detected"]],
    "#FF0000"
  )
})

test_that("location colours may name values not on the map", {
  expect_equal(
    location_palette(c("a", "b"), c(b = "black", z = "red")),
    c(a = "#257de0", b = "#000000")
  )
  expect_error(location_palette("a", c(z = "red")), "No name")
})

test_that("every map draws the colours given", {
  colour_of <- \(map, class) {
    points <- drawn(map)
    unique(points$.colour[points$.class == class])
  }
  expect_equal(
    colour_of(map_locations(gRs::gRs_data, colours = "red"), "Location"),
    "#FF0000"
  )

  concentrations <- map_concentrations(
    phosphorus(),
    breaks = 0.02,
    colours = c("yellow", "red")
  )
  expect_equal(colour_of(concentrations, "> 0.02"), "#FF0000")
  expect_match(legend_html(concentrations), "#FF0000")

  exceedances <- map_exceedances(
    phosphorus(criteria = 0.0001),
    colours = c("Exceeds guideline" = "black")
  )
  expect_equal(colour_of(exceedances, "Exceeds guideline"), "#000000")

  trends <- gRs::mann_kendall_test(phosphorus())
  class <- trends$trend[[1]]
  map <- map_trends(trends, colours = rlang::set_names("black", class))
  expect_equal(colour_of(map, class), "#000000")
})

test_that("pale points are outlined", {
  pale <- drawn(map_locations(gRs::gRs_data, colours = "ivory"))
  expect_equal(unique(pale$.stroke), "#666666")
  dark <- drawn(map_locations(gRs::gRs_data))
  expect_equal(unique(dark$.stroke), "#ffffff")
})
