#' Save a map as a figure for a report
#'
#' Saves a map to a PNG or PDF file of a set printed size, with its legend, scale
#' bar and basemap credit. Buttons, such as the zoom control, are left out. Add a
#' [north_arrow()] first where the figure needs one.
#'
#' The map is saved as it was built, not as it was last panned, zoomed or
#' filtered on screen. Set `bounds`, or `center` and `zoom`, in the `map_*()`
#' function to change the view. Popups are not saved, though [callouts()] are,
#' and maps from [map_timeslider()] cannot be. The figure in a PDF is an image
#' too, so `dpi` applies to both formats.
#'
#' Text and points print at the same size whatever the `dpi`. Give a larger
#' `width` and `height` to fit more around them.
#'
#' Needs the \pkg{chromote} package, the Google Chrome browser (or another based
#' on Chromium) and an internet connection.
#'
#' @param map a map from one of the `map_*()` functions, or
#'   [mapgl::maplibre()].
#' @param save_path full file path, including filename, to write the figure to.
#'   Ends in `.png` or `.pdf`. An existing file is replaced.
#' @param width,height printed size of the figure, in `units`. The default fits
#'   between the margins of a portrait A4 page.
#' @param units units of `width` and `height`: `"cm"` (default), `"mm"` or
#'   `"in"`.
#' @param dpi resolution in dots per inch. Default `300`.
#' @param legend,scale_bar include the legends and the scale bar. Default `TRUE`.
#' @param delay extra seconds to wait before saving, where layers added to the
#'   map are slow to draw. Default `0`.
#'
#' @returns `save_path`, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' map_concentrations(gRs::gRs_data, filter_analyte = "Phosphorus") |>
#'   north_arrow() |>
#'   map_to_figure("phosphorus.png")
#'
#' # a landscape A4 page of imagery
#' map_locations(gRs::gRs_data, style = basemap("satellite")) |>
#'   north_arrow() |>
#'   map_to_figure("locations.pdf", width = 25, height = 16)
#' }
map_to_figure <- function(
  map,
  save_path,
  width = 16,
  height = 10,
  units = c("cm", "mm", "in"),
  dpi = 300,
  legend = TRUE,
  scale_bar = TRUE,
  delay = 0
) {
  units <- rlang::arg_match(units)
  check_figure_map(map)
  format <- figure_format(save_path)
  check_positive(width)
  check_positive(height)
  check_positive(dpi)
  rlang::check_installed("chromote", reason = "to save maps as figures.")

  inches <- c(width, height) / c(cm = 2.54, mm = 25.4, "in" = 1)[[units]]
  # Browsers lay a page out at 96 pixels to the inch.
  pixels <- as.integer(round(inches * 96))
  scale <- dpi / 96

  image <- map |>
    figure_widget(pixels, scale) |>
    capture_map(pixels, scale, legend, scale_bar, delay)

  if (format == "png") {
    png::writePNG(image, save_path, dpi = dpi)
  } else {
    grDevices::pdf(save_path, width = inches[[1]], height = inches[[2]])
    on.exit(grDevices::dev.off())
    grid::grid.raster(image, width = 1, height = 1)
  }
  invisible(save_path)
}

#' @noRd
check_figure_map <- function(map, call = rlang::caller_env()) {
  if (!inherits(map, "maplibregl")) {
    cli::cli_abort(
      "{.arg map} must be a map from one of the {.code map_*()} functions.",
      call = call
    )
  }
  if (!is.null(map$x$slider_control)) {
    cli::cli_abort(
      c(
        "A map with a slider cannot be saved, as the figure would not say which
         round it shows.",
        "i" = "Map one round with {.code map_concentrations(round = )}."
      ),
      call = call
    )
  }
}

#' @returns `"png"` or `"pdf"`
#' @noRd
figure_format <- function(save_path, call = rlang::caller_env()) {
  if (!rlang::is_string(save_path)) {
    cli::cli_abort("{.arg save_path} must be a single file path.", call = call)
  }
  format <- tolower(tools::file_ext(save_path))
  if (!format %in% c("png", "pdf")) {
    cli::cli_abort(
      "{.arg save_path} must end in {.val .png} or {.val .pdf}.",
      call = call
    )
  }
  if (!dir.exists(dirname(save_path))) {
    cli::cli_abort(
      "The folder {.path {dirname(save_path)}} does not exist.",
      call = call
    )
  }
  format
}

#' @noRd
check_positive <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!rlang::is_bare_numeric(x, n = 1) || !is.finite(x) || x <= 0) {
    cli::cli_abort("{.arg {arg}} must be a single positive number.", call = call)
  }
}

#' Set a map up to be drawn at the resolution of the figure
#' @param pixels width and height of the page
#' @param scale image pixels to each page pixel
#' @noRd
figure_widget <- function(map, pixels, scale) {
  map$width <- paste0(pixels[[1]], "px")
  map$height <- paste0(pixels[[2]], "px")
  map$x$additional_params <- utils::modifyList(
    as.list(map$x$additional_params),
    list(
      pixelRatio = scale,
      # MapLibre stops at 4096 pixels by default.
      maxCanvasSize = ceiling(pixels * scale),
      attributionControl = list(compact = FALSE),
      fadeDuration = 0
    )
  )
  map$x$style <- sharpen_imagery(map$x$style, scale)
  htmlwidgets::onRender(map, PREPARE_FIGURE)
}

#' Request closer imagery, to suit the resolution
#'
#' Other tiles have text drawn on them, which would shrink.
#' @noRd
sharpen_imagery <- function(style, scale) {
  if (!is.list(style)) {
    return(style)
  }
  closer <- 2^max(0, round(log2(scale)))
  style$sources <- purrr::map(style$sources, \(source) {
    if (any(grepl("/World_Imagery/", unlist(source$tiles), fixed = TRUE))) {
      source$tileSize <- source$tileSize / closer
    }
    source
  })
  style
}

#' Draw a map in a browser and take its picture
#'
#' `mapgl::save_map()` does the same, but its `image_scale` has no effect on
#' Windows and it does not wait for every tile.
#' @returns an array, as from [png::readPNG()]
#' @noRd
capture_map <- function(
  map,
  pixels,
  scale,
  legend,
  scale_bar,
  delay,
  call = rlang::caller_env()
) {
  folder <- tempfile("gRsmaps_")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  page <- file.path(folder, "map.html")
  htmlwidgets::saveWidget(map, page, selfcontained = FALSE)

  browser <- chromote::ChromoteSession$new(
    width = pixels[[1]],
    height = pixels[[2]]
  )
  on.exit(browser$close(), add = TRUE)
  browser$default_timeout <- MAP_TIMEOUT
  browser$set_viewport_size(pixels[[1]], pixels[[2]], zoom = scale)
  browser$go_to(paste0(
    "file:///",
    utils::URLencode(normalizePath(page, "/"))
  ))

  hidden <- c(HIDDEN_CONTROLS, if (!legend) ".mapboxgl-legend")
  if (!scale_bar) {
    hidden <- c(hidden, ".maplibregl-ctrl-scale")
  }
  state <- browser$Runtime$evaluate(
    sprintf(
      WAIT_FOR_MAP,
      paste(hidden, collapse = ", "),
      FIGURE_CSS,
      MAP_TIMEOUT * 1000
    ),
    awaitPromise = TRUE,
    returnByValue = TRUE,
    timeout_ = MAP_TIMEOUT + 10
  )$result$value
  if (!isTRUE(state$drawn)) {
    cli::cli_abort(
      c(
        "The map was not drawn within {MAP_TIMEOUT} seconds.",
        "i" = "Check the internet connection, which the basemap needs.",
        "x" = state$error
      ),
      call = call
    )
  }
  if (!is.null(state$error)) {
    cli::cli_warn(
      c("Part of the map may be missing from the figure.", "x" = state$error),
      call = call
    )
  }

  covered <- unique(unlist(state$covered))
  if (length(covered) > 0) {
    cli::cli_warn(
      c(
        "A legend covers {length(covered)} location{?s} in the figure:
         {.val {covered}}.",
        "i" = "Set a larger {.arg width} and {.arg height}, wider {.arg bounds}
               for the map, or {.code legend = FALSE}."
      ),
      call = call
    )
  }

  Sys.sleep(delay)
  strips <- figure_strips(pixels, scale) |>
    purrr::imap(\(strip, i) {
      image <- file.path(folder, paste0("strip-", i, ".png"))
      browser$screenshot(image, cliprect = strip, scale = scale, delay = 0.2)
      png::readPNG(image)
    })
  purrr::map(1:3, \(channel) {
    do.call(rbind, purrr::map(strips, \(strip) strip[, , channel]))
  }) |>
    simplify2array()
}

#' Divide a page into strips the browser can send
#'
#' It sends at most 32 MB at a time. Strips are whole inches tall, so they meet
#' on a whole image pixel.
#' @returns a list of left, top, width and height, in page pixels
#' @noRd
figure_strips <- function(pixels, scale) {
  inch <- pixels[[1]] * 96 * scale^2
  tall <- 96 * max(1, floor(5e6 / inch))
  top <- seq(0, pixels[[2]] - 1, by = tall)
  purrr::map(top, \(y) c(0, y, pixels[[1]], min(tall, pixels[[2]] - y)))
}

MAP_TIMEOUT <- 120

HIDDEN_CONTROLS <- c(
  ".maplibregl-ctrl-group", ".maplibregl-ctrl-geocoder", ".layers-control",
  ".mapgl-measurement-box", ".mapgl-coordinates-control", ".maptiler-ctrl",
  ".gRsmaps-callout-close"
)

# Keeps the credit clear of the scale bar.
FIGURE_CSS <- paste(
  ".maplibregl-ctrl-attrib { font-size: 9px !important; line-height: 1.3;",
  "max-width: calc(100vw - 140px); text-align: right; }"
)

# MapLibre draws the edges of a map from coarser tiles, which suits a tilted map
# but cuts through the place names on a flat one.
PREPARE_FIGURE <- r"(function(el) {
  el.map.once('style.load', () => {
    if (el.map.getPitch() > 0) return;
    Object.keys(el.map.getStyle().sources).forEach((id) => {
      el.map.getSource(id).calculateTileZoom = (zoom) => zoom;
    });
    el.map.triggerRepaint();
  });
  el.map.on('error', (e) => {
    el.mapError = el.mapError || String((e.error && e.error.message) || e.error);
  });
})"

# Hides the controls, waits for the tiles, callouts and fonts, then looks for locations
# under a legend.
WAIT_FOR_MAP <- r"(new Promise((resolve) => {
  const css = document.createElement('style');
  css.textContent = '%s { display: none !important; } %s';
  document.head.appendChild(css);
  const covered = (el) => {
    if (!el.map.getLayer('locations')) return [];
    const boxes = [...el.querySelectorAll('.mapboxgl-legend')]
      .map((legend) => legend.getBoundingClientRect());
    const page = el.getBoundingClientRect();
    return el.map.queryRenderedFeatures({ layers: ['locations'] })
      .filter((point) => {
        const at = el.map.project(point.geometry.coordinates);
        const x = at.x + page.left;
        const y = at.y + page.top;
        return boxes.some((box) => x > box.left && x < box.right &&
          y > box.top && y < box.bottom);
      })
      .map((point) => point.properties.location_code);
  };
  const start = Date.now();
  const check = () => {
    const el = document.querySelector('.maplibregl.html-widget');
    const map = el && el.map;
    const state = (drawn) => resolve({
      drawn: drawn,
      covered: drawn ? covered(el) : [],
      ...(el && el.mapError ? { error: el.mapError } : {})
    });
    if (map && map._initialStyleLoaded && map.loaded() &&
      map.areTilesLoaded() && !(el.callouts && !el.callouts.placed)) {
      return document.fonts.ready.then(() => state(true));
    }
    if (Date.now() - start > %d) return state(false);
    setTimeout(check, 100);
  };
  check();
}))"
