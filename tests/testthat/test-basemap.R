test_that("Esri basemaps are image tiles with fonts and a credit", {
  for (name in c("satellite", "hybrid", "topographic", "streets")) {
    style <- basemap(name)
    expect_match(style$glyphs, "{fontstack}", fixed = TRUE)
    for (source in style$sources) {
      expect_match(source$tiles[[1]], "/{z}/{y}/{x}", fixed = TRUE)
      expect_match(source$attribution, "Esri")
    }
    expect_equal(purrr::map_chr(style$layers, "source"), names(style$sources))
  }
})

test_that("hybrid draws place names over the imagery", {
  tiles <- purrr::map_chr(basemap("hybrid")$sources, \(x) x$tiles[[1]])
  expect_match(tiles[[1]], "World_Imagery")
  expect_match(tiles[[2]], "World_Boundaries_and_Places")
})

test_that("CARTO basemaps are style URLs", {
  expect_equal(basemap("light"), mapgl::carto_style("positron"))
  expect_equal(basemap("dark"), mapgl::carto_style("dark-matter"))
})

test_that("max_zoom can be changed", {
  expect_equal(basemap("satellite")$sources[[1]]$maxzoom, 18)
  expect_equal(basemap("satellite", max_zoom = 20)$sources[[1]]$maxzoom, 20)
  expect_error(basemap("satellite", max_zoom = "far"), "single number")
})

test_that("an unknown basemap is an error", {
  expect_error(basemap("moon"), "must be one of")
})

test_that("every map draws on a basemap", {
  style <- basemap("satellite")
  maps <- list(
    map_locations(gRs::gRs_data, style = style),
    map_concentrations(phosphorus(), style = style),
    map_exceedances(phosphorus(criteria = 0.02), style = style),
    map_trends(gRs::mann_kendall_test(phosphorus()), style = style)
  )
  for (map in maps) {
    expect_equal(map$x$style, style)
    expect_equal(nrow(drawn(map)), 8)
  }
})
