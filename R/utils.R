CHEMISTRY_COLUMNS <- c(
  "location_code", "chem_name", "concentration", "detect_flag", "output_unit"
)

#' @noRd
check_columns <- function(
  data,
  required,
  arg = "data",
  call = rlang::caller_env()
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg {arg}} must be a data frame.", call = call)
  }
  missing <- setdiff(required, names(data))
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.arg {arg}} is missing required column{?s}: {.field {missing}}.",
      call = call
    )
  }
  invisible(data)
}

# Options of a MapLibre map that mapgl::maplibre() passes on.
MAP_OPTIONS <- c(
  "anisotropicFilterPitch", "attributionControl", "bearingSnap", "boxZoom",
  "cancelPendingTileRequestsWhileZooming", "canvasContextAttributes",
  "centerClampedToGround", "clickTolerance", "cooperativeGestures",
  "crossSourceCollisions", "doubleClickZoom", "dragPan", "dragRotate",
  "elevation", "experimentalZoomLevelsToOverscale", "fadeDuration",
  "fitBoundsOptions", "hash", "interactive", "keyboard", "locale",
  "localIdeographFontFamily", "logoPosition", "maplibreLogo", "maxBounds",
  "maxCanvasSize", "maxPitch", "maxTileCacheSize", "maxTileCacheZoomLevels",
  "maxZoom", "minPitch", "minZoom", "pitchWithRotate", "reduceMotion",
  "refreshExpiredTiles", "renderWorldCopies", "roll", "rollEnabled",
  "scrollZoom", "touchPitch", "touchZoomRotate", "trackResize",
  "transformCameraUpdate", "transformConstrain", "transformRequest",
  "validateStyle", "zoomSnap"
)

#' Stop at arguments mapgl would ignore, such as a misspelt name
#' @noRd
check_map_options <- function(
  ...,
  arguments = rlang::fn_fmls_names(rlang::caller_fn()),
  call = rlang::caller_env()
) {
  given <- names(rlang::enquos(...))
  if (any(given == "")) {
    cli::cli_abort("Arguments in {.arg ...} must be named.", call = call)
  }
  options <- c(rlang::fn_fmls_names(mapgl::maplibre), MAP_OPTIONS)
  unknown <- setdiff(given, options)
  if (length(unknown) == 0) {
    return(invisible())
  }

  known <- setdiff(c(arguments, options), "...")
  hints <- purrr::map_chr(unknown, \(name) {
    distance <- utils::adist(name, known, ignore.case = TRUE)
    if (min(distance) <= 2) known[[which.min(distance)]] else NA_character_
  })
  hints <- unique(hints[!is.na(hints)])
  cli::cli_abort(
    c(
      "Unknown argument{?s}: {.arg {unknown}}.",
      "i" = if (length(hints) > 0) "Did you mean {.arg {hints}}?"
    ),
    call = call
  )
}

#' Location codes as text, so 101 and "101" are the same location
#' @noRd
code_text <- function(x) {
  if (!is.numeric(x)) {
    return(as.character(x))
  }
  # as.character() would write 100000 as "1e+05".
  text <- trimws(formatC(x, digits = 15, format = "fg"))
  dplyr::if_else(is.na(x), NA_character_, text)
}

#' @noRd
with_text_codes <- function(data) {
  data |>
    dplyr::ungroup() |>
    dplyr::mutate(location_code = code_text(.data$location_code))
}

#' Keep the analytes asked for, all of them by default
#' @noRd
filter_analytes <- function(data, filter_analyte, call = rlang::caller_env()) {
  if (is.null(filter_analyte)) {
    return(data)
  }
  unknown <- setdiff(filter_analyte, data$chem_name)
  if (length(unknown) > 0) {
    cli::cli_abort(
      "{.arg filter_analyte} not found in {.field chem_name}: {.val {unknown}}.",
      call = call
    )
  }
  dplyr::filter(data, .data$chem_name %in% filter_analyte)
}

#' Keep a single analyte
#' @noRd
filter_one_analyte <- function(
  data,
  filter_analyte,
  call = rlang::caller_env()
) {
  data <- filter_analytes(data, filter_analyte, call = call)
  analytes <- unique(data$chem_name)
  if (length(analytes) != 1) {
    cli::cli_abort(
      c(
        "One analyte can be mapped at a time, not {length(analytes)}.",
        "i" = "Choose one with {.arg filter_analyte}."
      ),
      call = call
    )
  }
  data
}

#' The unit results share, or an error where they do not
#'
#' A result with no unit cannot be compared with one that has a unit.
#' @noRd
one_unit <- function(data, call = rlang::caller_env()) {
  units <- unique(as.character(data[["output_unit"]]))
  units <- dplyr::coalesce(units, "no unit")
  if (length(units) > 1) {
    cli::cli_abort(
      c(
        "Results are reported in more than one unit: {.val {units}}.",
        "i" = "Filter {.field output_unit} to one unit before mapping."
      ),
      call = call
    )
  }
  if (length(units) == 0) "no unit" else units
}

#' Read fraction codes as "Total", "Dissolved" or `NA`
#'
#' esdat files a filtered result as `F`, EQuIS as `D`.
#' @noRd
fraction_names <- function(data) {
  code <- toupper(trimws(data[["fraction"]] %||% rep(NA, nrow(data))))
  dplyr::case_when(
    code %in% c("F", "D", "FILTERED", "DISSOLVED") ~ "Dissolved",
    code %in% c("T", "TOTAL") ~ "Total"
  )
}

#' The fraction results share, or an error where dissolved is mixed with others
#' @returns `"Total"`, `"Dissolved"`, or `NULL` where not every result says
#' @noRd
one_fraction <- function(data, before = "mapping", call = rlang::caller_env()) {
  fractions <- unique(fraction_names(data))
  if (all(c("Total", "Dissolved") %in% fractions)) {
    cli::cli_abort(
      c(
        "Total and dissolved results cannot be mapped together.",
        "i" = "Filter {.field fraction} to one of them before {before}."
      ),
      call = call
    )
  }
  if ("Dissolved" %in% fractions && anyNA(fractions)) {
    cli::cli_abort(
      c(
        "Dissolved results cannot be mapped with results of an unknown
         fraction.",
        "i" = "Filter {.field fraction} to one of them before {before}."
      ),
      call = call
    )
  }
  if (length(fractions) == 1 && !is.na(fractions)) fractions
}

#' Analyte names that say when a result is dissolved
#'
#' [gRs::data_processor()] already names them so. Other tables may not.
#' @noRd
analyte_names <- function(data) {
  dplyr::if_else(
    fraction_names(data) %in% "Dissolved" &
      !grepl("^dissolved\\b", data$chem_name, ignore.case = TRUE),
    paste("Dissolved", data$chem_name),
    data$chem_name
  )
}

#' The highest result of each analyte at each location in a round
#' @noRd
max_by_location <- function(data, round_col, round, group_vars = NULL) {
  # Grouped by a copy, as min_max_locations() still reads location_code.
  data |>
    dplyr::mutate(.location = .data$location_code) |>
    gRs::min_max_locations(
      n_max = 1,
      n_min = 0,
      round_col = {{ round_col }},
      round = round,
      group_vars = c(".location", group_vars),
      quiet = TRUE
    )
}

#' Name the round a gRs table reports on
#' @noRd
round_label <- function(x) {
  round <- attr(x, "round")
  paste0(gsub("_", " ", round$column), ": ", format(round$round))
}

#' @noRd
format_number <- function(x, digits = 3) {
  purrr::map_chr(x, \(value) {
    if (is.na(value)) {
      return(NA_character_)
    }
    format(signif(value, digits), big.mark = ",", scientific = FALSE, digits = 15)
  })
}

#' Results as reported, e.g. "<0.005 mg/L"
#' @noRd
format_result <- function(data) {
  reported <- data[["prefix"]] %||% rep(NA, nrow(data))
  prefix <- dplyr::case_when(
    !data$detect_flag %in% "Y" ~ "<",
    reported %in% ">" ~ ">",
    .default = ""
  )
  trimws(paste0(
    prefix,
    format_number(data$concentration, digits = 7),
    " ",
    dplyr::coalesce(as.character(data$output_unit), "")
  ))
}

#' One value of a column as text, `NA` where the column is absent
#' @noRd
pluck_text <- function(data, col, i) {
  if (!col %in% names(data)) {
    return(NA_character_)
  }
  as.character(data[[col]][[i]])
}
