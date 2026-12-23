test_that("arguments that cannot make a figure are errors", {
  map <- map_locations(gRs::gRs_data)
  expect_snapshot(error = TRUE, {
    map_to_figure(gRs::gRs_data, "map.png")
    map_to_figure(map, "map.docx")
    map_to_figure(map, c("a.png", "b.png"))
    map_to_figure(map, "no-such-folder/map.png")
    map_to_figure(map, "map.png", width = 0)
    map_to_figure(map, "map.png", dpi = "high")
    map_to_figure(map, "map.png", units = "px")
  })
})

test_that("maps with a slider are not saved", {
  map <- map_timeslider(phosphorus())
  expect_snapshot(map_to_figure(map, "map.png"), error = TRUE)
})

test_that("maps are drawn at the resolution of the figure", {
  map <- map_locations(gRs::gRs_data)
  figure <- figure_widget(map, pixels = c(1587L, 1123L), scale = 300 / 96)

  expect_equal(figure$width, "1587px")
  expect_equal(figure$height, "1123px")
  params <- figure$x$additional_params
  expect_equal(params$pixelRatio, 3.125)
  expect_equal(params$maxCanvasSize, c(4960, 3510))
  expect_equal(params$attributionControl, list(compact = FALSE))
  expect_equal(params$bounds, map$x$additional_params$bounds)
})

test_that("only imagery without text is requested closer", {
  tile_sizes <- function(name, scale) {
    style <- sharpen_imagery(basemap(name), scale)
    unname(purrr::map_dbl(style$sources, "tileSize"))
  }
  expect_equal(tile_sizes("satellite", 300 / 96), 64)
  expect_equal(tile_sizes("hybrid", 300 / 96), c(64, 256))
  expect_equal(tile_sizes("topographic", 300 / 96), 256)
  expect_equal(tile_sizes("satellite", 0.5), 256)
  expect_equal(sharpen_imagery(basemap("light"), 3), basemap("light"))
})

test_that("figures have the size and resolution asked for", {
  skip_if_no_browser()
  map <- north_arrow(map_locations(gRs::gRs_data))
  path <- withr::local_tempfile(fileext = ".png")

  expect_equal(
    map_to_figure(map, path, width = 80, height = 50, units = "mm", dpi = 200),
    path
  )
  image <- png::readPNG(path, info = TRUE)
  expect_equal(dim(image)[1:2], c(50, 80) / 25.4 * 200, tolerance = 0.01)
  expect_equal(attr(image, "info")$dpi, c(200, 200), tolerance = 0.01)
})

test_that("figures can be saved to PDF", {
  skip_if_no_browser()
  path <- withr::local_tempfile(fileext = ".pdf")
  map_to_figure(map_locations(gRs::gRs_data), path, width = 8, height = 5)

  pdf <- readBin(path, "raw", file.size(path))
  expect_equal(rawToChar(pdf[1:4]), "%PDF")
  expect_length(grepRaw("MediaBox [0 0 226 141]", pdf, fixed = TRUE), 1)
})

test_that("large figures are captured in strips that meet on a pixel", {
  expect_equal(figure_strips(c(605L, 378L), 300 / 96), list(c(0, 0, 605, 378)))

  strips <- do.call(rbind, figure_strips(c(1587L, 1123L), 300 / 96))
  expect_equal(sum(strips[, 4]), 1123)
  expect_equal(strips[-1, 2], cumsum(strips[-nrow(strips), 4]))
  expect_equal((strips[, 2] * 300 / 96) %% 1, rep(0, nrow(strips)))
})

test_that("locations under a legend are reported", {
  skip_if_no_browser()
  map <- map_concentrations(phosphorus(), radius = c(5, 18))
  path <- withr::local_tempfile(fileext = ".png")

  expect_warning(map_to_figure(map, path, dpi = 96), "LOC_07")
  expect_no_warning(map_to_figure(map, path, dpi = 96, legend = FALSE))
})
