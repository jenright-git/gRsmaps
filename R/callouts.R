#' Label locations with movable callouts
#'
#' Shows the hover text or popups of many locations at once, each in a box with a
#' line to its point. The boxes are placed clear of one another where there is
#' room.
#'
#' On the map:
#' * Drag a callout to move it. Hover over it afterwards for its position, to
#'   copy into `positions`.
#' * Close a callout with the button at its corner. Click a point to open its
#'   callout again, or bring it to the front.
#'
#' Callouts follow the legend and the slider of [map_timeslider()], and replace
#' the location code beside their point. [map_to_figure()] keeps them, but
#' draws the map as it was built. Set `locations` and `positions` to choose
#' which callouts a figure has, and where.
#'
#' @param map a map from one of the `map_*()` functions.
#' @param locations location codes to show callouts for. Default `NULL`, all of
#'   them.
#' @param content what the callouts show:
#'   * `"tooltip"` (default): the line of text shown on hovering over a point.
#'     Clicking a point still opens its popup.
#'   * `"popup"`: the popup.
#'   * `"chart"`: the popup of [map_trends()] without its table of statistics, so
#'     more fit on the map.
#'
#'   With popups and charts, clicking a point opens its callout in place of the
#'   popup, so several can be open. They are large, so choose `locations` where
#'   there are many.
#' @param positions optional named list of where to place callouts, by location
#'   code. Each is the distance in pixels of the centre of the callout to the
#'   right of and above its point, e.g. `list("LOC_01" = c(60, 40))`. Use
#'   negative numbers for left and below. The others are placed automatically.
#' @param hidden start with no callouts, and click points to open the ones to
#'   show. Default `FALSE`. Cannot be used with `locations`.
#'
#' @returns The map, with callouts.
#' @export
#'
#' @examples
#' map_concentrations(gRs::gRs_data, filter_analyte = "Phosphorus") |>
#'   callouts()
#'
#' # chosen locations, one of them placed by hand
#' map_concentrations(gRs::gRs_data, filter_analyte = "Phosphorus") |>
#'   callouts(
#'     locations = c("LOC_03", "LOC_05"),
#'     positions = list("LOC_03" = c(-80, -60))
#'   )
#'
#' # compare the charts of several locations
#' gRs::gRs_data |>
#'   gRs::mann_kendall_test() |>
#'   map_trends(filter_analyte = "Phosphorus") |>
#'   callouts(locations = c("LOC_01", "LOC_03", "LOC_05"), content = "chart")
#'
#' # start with none, and click points to open their charts
#' gRs::gRs_data |>
#'   gRs::mann_kendall_test() |>
#'   map_trends(filter_analyte = "Phosphorus") |>
#'   callouts(content = "chart", hidden = TRUE)
callouts <- function(
  map,
  locations = NULL,
  content = c("tooltip", "popup", "chart"),
  positions = NULL,
  hidden = FALSE
) {
  content <- rlang::arg_match(content)
  if (!rlang::is_bool(hidden)) {
    cli::cli_abort("{.arg hidden} must be {.code TRUE} or {.code FALSE}.")
  }
  if (hidden && !is.null(locations)) {
    cli::cli_abort(c(
      "{.arg locations} cannot be used with {.code hidden = TRUE}.",
      "i" = "Use {.arg locations} to start with some callouts, or
             {.arg hidden} to start with none."
    ))
  }
  points <- mapped_points(map)
  codes <- unique(points$location_code)
  if (hidden) {
    locations <- character()
  }
  locations <- if (is.null(locations)) codes else unique(code_text(locations))
  check_mapped(locations, codes, "locations")
  check_positions(positions)
  check_mapped(names(positions), codes, "positions")

  if (content == "chart" && !any(grepl("<svg", points$.popup, fixed = TRUE))) {
    cli::cli_abort(c(
      "The popups of {.arg map} have no charts.",
      "i" = "Use {.fn map_trends}, or {.code content = \"popup\"}."
    ))
  }

  if (content != "tooltip") {
    map$x$layers <- purrr::map(map$x$layers, \(layer) {
      if (layer$id == "locations") layer$popup <- NULL
      layer
    })
  }
  htmlwidgets::onRender(
    map,
    CALLOUTS,
    # Lists, so that one value is still an array in the browser.
    list(
      locations = as.list(locations),
      content = content,
      positions = purrr::map(positions, as.list)
    )
  )
}

#' The columns of the points a map was given to draw
#' @noRd
mapped_points <- function(map, call = rlang::caller_env()) {
  layer <- if (inherits(map, "maplibregl")) {
    purrr::detect(map$x$layers, \(layer) layer$id == "locations")
  }
  if (is.null(layer)) {
    cli::cli_abort(
      "{.arg map} must be a map from one of the {.code map_*()} functions.",
      call = call
    )
  }
  jsonlite::fromJSON(layer$source$data)$features$properties
}

#' @noRd
check_mapped <- function(given, codes, arg, call = rlang::caller_env()) {
  unknown <- setdiff(given, codes)
  if (length(unknown) > 0) {
    cli::cli_abort(
      "{.arg {arg}} not found on the map: {.val {unknown}}.",
      call = call
    )
  }
}

#' @noRd
check_positions <- function(positions, call = rlang::caller_env()) {
  valid <- is.null(positions) ||
    (is.list(positions) &&
      rlang::is_dictionaryish(positions) &&
      all(purrr::map_lgl(positions, \(x) {
        rlang::is_bare_numeric(x, n = 2) && all(is.finite(x))
      })))
  if (!valid) {
    cli::cli_abort(
      c(
        "{.arg positions} must be a list of two numbers for each location.",
        "i" = "For example, {.code list(\"LOC_01\" = c(60, 40))}."
      ),
      call = call
    )
  }
}

# The line and the box are separate markers, so lines pass under every box.
# Callouts are redrawn from the points in view, which the legend and slider
# filter.
CALLOUTS <- r"(function(el, x, options) {
  const map = el.map;
  const callouts = new Map();
  const open = new Set(options.locations);
  const state = el.callouts = { placed: false };
  const popups = options.content !== 'tooltip';
  let top = 1;
  // Keeps callouts brought to the front under the legends and controls.
  map.getCanvasContainer().style.isolation = 'isolate';

  const css = document.createElement('style');
  css.textContent = `
    .gRsmaps-callout { z-index: 1; }
    .gRsmaps-callout-line { width: 0; height: 0; pointer-events: none; }
    .gRsmaps-callout-line div { position: absolute; }
    .gRsmaps-callout-line svg { display: block; }
    .gRsmaps-callout-body { cursor: grab; touch-action: none;
      user-select: none; }
    .gRsmaps-callout-popup { width: max-content; max-width: 400px;
      box-shadow: 0 1px 4px rgba(0, 0, 0, 0.4); }
    .gRsmaps-callout-text { padding: 3px 7px; border: 1px solid #666666;
      border-radius: 4px; background: #ffffff; color: #191919;
      font: 11px/1.4 'Open Sans', Arial, sans-serif; white-space: nowrap; }
    .gRsmaps-callout-text + .gRsmaps-callout-close { position: absolute; top: -9px; right: -9px;
      width: 18px; height: 18px; padding: 0; border: 1px solid #666666;
      border-radius: 50%; background: #ffffff; color: #191919;
      font: 12px/1 Arial, sans-serif; cursor: pointer; opacity: 0; }
    .gRsmaps-callout:hover .gRsmaps-callout-close,
    .gRsmaps-callout .gRsmaps-callout-close:focus-visible { opacity: 1; }
    @media (hover: none) {
      .gRsmaps-callout .gRsmaps-callout-close { opacity: 1; }
    }`;
  el.appendChild(css);

  const move = (callout, offset) => {
    callout.offset = offset;
    callout.box.setOffset(offset);
    // For mapgl::add_screenshot_control(), which cuts off anything outside the
    // image and misplaces one with a position of its own.
    const corner = offset.map((to) => Math.min(0, to) - 2);
    const size = offset.map((to) => Math.abs(to) + 4);
    const image = callout.line.parentElement;
    image.parentElement.style.left = `${corner[0]}px`;
    image.parentElement.style.top = `${corner[1]}px`;
    image.setAttribute('width', size[0]);
    image.setAttribute('height', size[1]);
    callout.line.setAttribute('x1', -corner[0]);
    callout.line.setAttribute('y1', -corner[1]);
    callout.line.setAttribute('x2', offset[0] - corner[0]);
    callout.line.setAttribute('y2', offset[1] - corner[1]);
  };

  const raise = (callout) => {
    callout.box.getElement().style.zIndex = ++top;
  };

  const create = (code, at) => {
    const lineBox = document.createElement('div');
    lineBox.className = 'gRsmaps-callout-line';
    lineBox.innerHTML =
      "<div><svg><line stroke='#444444' stroke-width='1.2'/></svg></div>";
    const box = document.createElement('div');
    box.className = 'gRsmaps-callout';
    box.dataset.location = code;
    const text = document.createElement('div');
    text.className = 'gRsmaps-callout-body ' + (popups ?
      'maplibregl-popup-content gRsmaps-callout-popup' :
      'gRsmaps-callout-text');
    const close = document.createElement('button');
    close.className = 'gRsmaps-callout-close' +
      (popups ? ' maplibregl-popup-close-button' : '');
    close.type = 'button';
    close.textContent = '\u00d7';
    close.setAttribute('data-html2canvas-ignore', '');
    close.setAttribute('aria-label', `Close the callout of ${code}`);
    box.append(text, close);

    const callout = {
      text: text,
      line: lineBox.querySelector('line'),
      markers: [lineBox, box].map((element) =>
        new maplibregl.Marker({ element: element }).setLngLat(at).addTo(map))
    };
    callout.box = callout.markers[1];
    callout.show = (shown) => [lineBox, box].forEach((element) => {
      element.style.display = shown ? '' : 'none';
    });

    // Keep the map from moving, or opening a popup, under the callout.
    ['mousedown', 'touchstart', 'click', 'dblclick'].forEach((type) =>
      box.addEventListener(type, (e) => e.stopPropagation()));
    close.addEventListener('click', () => {
      open.delete(code);
      sync();
    });
    text.addEventListener('pointerdown', (e) => {
      if (e.button !== 0) return;
      raise(callout);
      const from = [e.clientX - callout.offset[0], e.clientY - callout.offset[1]];
      const drag = (e) => {
        move(callout, [e.clientX - from[0], e.clientY - from[1]]);
        const [right, down] = callout.offset.map(Math.round);
        text.title = `${JSON.stringify(code)} = c(${right}, ${0 - down})`;
      };
      const stop = () => {
        text.removeEventListener('pointermove', drag);
        text.removeEventListener('pointerup', stop);
        text.removeEventListener('pointercancel', stop);
      };
      text.setPointerCapture(e.pointerId);
      text.addEventListener('pointermove', drag);
      text.addEventListener('pointerup', stop);
      text.addEventListener('pointercancel', stop);
    });

    const position = options.positions && options.positions[code];
    if (position) move(callout, [position[0], -position[1]]);
    return callout;
  };

  const overlap = (a, b) =>
    Math.max(0, Math.min(a[2], b[2]) - Math.max(a[0], b[0])) *
    Math.max(0, Math.min(a[3], b[3]) - Math.max(a[1], b[1]));

  // Try places around each point, nearest first, for the least overlap with
  // points, controls and other callouts.
  const place = (shown) => {
    if (shown.every((callout) => callout.offset)) return;
    const page = el.getBoundingClientRect();
    const around = (callout, offset) => {
      const at = map.project(callout.box.getLngLat());
      const wide = callout.text.offsetWidth / 2 + 4;
      const high = callout.text.offsetHeight / 2 + 4;
      const [cx, cy] = [at.x + offset[0], at.y + offset[1]];
      return [cx - wide, cy - high, cx + wide, cy + high];
    };
    const taken = [...el.querySelectorAll('.mapboxgl-legend, .maplibregl-ctrl')]
      .map((control) => control.getBoundingClientRect())
      .map((box) => [box.left - page.left, box.top - page.top,
        box.right - page.left, box.bottom - page.top]);
    map.queryRenderedFeatures({ layers: ['locations'] }).forEach((point) => {
      const at = map.project(point.geometry.coordinates);
      taken.push([at.x - 10, at.y - 10, at.x + 10, at.y + 10]);
    });
    shown.filter((callout) => callout.offset).forEach((callout) =>
      taken.push(around(callout, callout.offset)));

    const waiting = shown.filter((callout) => !callout.offset);
    waiting.forEach((callout) => {
      const wide = callout.text.offsetWidth / 2 + 18;
      const high = callout.text.offsetHeight / 2 + 18;
      let best = [0, -high];
      let least = Infinity;
      const consider = (offset, gap) => {
        const box = around(callout, offset);
        if (gap >= least || box[0] < 0 || box[1] < 0 ||
          box[2] > page.width || box[3] > page.height) return;
        const cost = gap +
          100 * taken.reduce((sum, other) => sum + overlap(box, other), 0);
        if (cost < least) {
          least = cost;
          best = offset;
        }
      };
      for (let gap = 0; gap <= 240; gap += 20) {
        for (let i = 0; i < 16; i++) {
          const angle = (i * Math.PI) / 8 - Math.PI / 2;
          consider([Math.cos(angle) * (wide + gap),
            Math.sin(angle) * (high + gap)], gap);
        }
      }
      // Failing that, anywhere on the map. Slow with many callouts.
      if (least > 240 && waiting.length <= 20) {
        const at = map.project(callout.box.getLngLat());
        for (let left = wide; left < page.width - wide + 20; left += 20) {
          for (let down = high; down < page.height - high + 20; down += 20) {
            const offset = [left - at.x, down - at.y];
            consider(offset, Math.hypot(...offset));
          }
        }
      }
      move(callout, best);
      taken.push(around(callout, best));
    });
  };

  const sync = () => {
    const layer = map.getLayer('locations');
    if (!layer || !map.isSourceLoaded(layer.source)) return;
    const points = new Map();
    map.queryRenderedFeatures({ layers: ['locations'] }).forEach((point) => {
      const code = point.properties.location_code;
      if (open.has(code) && !points.has(code)) points.set(code, point);
    });
    points.forEach((point, code) => {
      if (!callouts.has(code)) {
        callouts.set(code, create(code, point.geometry.coordinates));
      }
      const callout = callouts.get(code);
      const html = point.properties[popups ? '.popup' : '.tooltip'];
      if (callout.html !== html) {
        callout.html = html;
        callout.text.innerHTML = html;
        if (options.content === 'chart') {
          callout.text.querySelectorAll('table').forEach((x) => x.remove());
        }
      }
    });
    callouts.forEach((callout, code) => callout.show(points.has(code)));
    place([...points.keys()].map((code) => callouts.get(code)));

    // A callout already names its location.
    if (map.getLayer('location-labels')) {
      const opacity = ['case',
        ['in', ['get', 'location_code'], ['literal', [...open]]], 0, 1];
      const now = map.getPaintProperty('location-labels', 'text-opacity');
      if (JSON.stringify(now) !== JSON.stringify(opacity)) {
        map.setPaintProperty('location-labels', 'text-opacity', opacity);
      }
    }
    state.placed = true;
  };

  // Not on idle, which waits for the basemap.
  let timer = null;
  map.on('render', () => {
    timer = timer || setTimeout(() => {
      timer = null;
      sync();
    }, 100);
  });
  map.on('click', 'locations', (e) => {
    const code = e.features[0].properties.location_code;
    open.add(code);
    sync();
    if (callouts.has(code)) raise(callouts.get(code));
  });
})"
