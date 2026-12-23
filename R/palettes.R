# Colours for map_locations(), in the order they are assigned.
LOCATION_COLOURS <- c(
  "#257de0", "#f47230", "#00b894", "#f2a600",
  "#ee7fac", "#008a17", "#6a4ce2", "#ec4647"
)

HOLLOW_COLOUR <- "#ffffff"
NO_RESULTS_COLOUR <- "#b0b0b0"

#' One colour per group, in order
#' @noRd
location_palette <- function(
  groups,
  colours = NULL,
  call = rlang::caller_env()
) {
  n <- length(groups)
  if (is_palette(colours)) {
    chosen <- palette_colours(colours, n, call = call)
  } else if (is.null(colours) || is_named(colours)) {
    chosen <- LOCATION_COLOURS
  } else {
    chosen <- as_colours(colours, call = call)
  }
  palette <- rlang::set_names(chosen[seq_len(n)], groups)

  if (is_named(colours)) {
    # Groups not in the data are ignored, so one set of colours suits many maps.
    named <- as_colours(colours, call = call)
    known <- intersect(names(named), groups)
    if (length(known) == 0) {
      cli::cli_abort(
        c(
          "No name in {.arg colours} is a value being mapped.",
          "i" = "The values are {.val {groups}}."
        ),
        call = call
      )
    }
    palette[known] <- named[known]
  }

  if (anyNA(palette)) {
    cli::cli_abort(
      c(
        "There are {n} values to colour, but not enough colours.",
        "i" = "Give {n} in {.arg colours}, or name one for each value."
      ),
      call = call
    )
  }
  palette
}

#' @noRd
exceedance_palette <- function(colours = NULL, call = rlang::caller_env()) {
  defaults <- c(
    "Exceeds guideline" = "#dc3c3d",
    "LOR above guideline" = "#fbb315",
    "Within guideline" = "#257de0",
    "No guideline" = "#9c9c9c",
    "No results" = HOLLOW_COLOUR
  )
  if (is_palette(colours)) {
    # Skips the third of four, so red-yellow-green gives red, amber and green.
    defaults[1:3] <- palette_colours(colours, 4, call = call)[c(1, 2, 4)]
    return(defaults)
  }
  replace_colours(defaults, colours, hollow = "No results", call = call)
}

# The pink-to-green of gRs::mann_kendall_heatmap(), darkened to read as points.
#' @noRd
trend_palette <- function(colours = NULL, call = rlang::caller_env()) {
  defaults <- c(
    "Increasing" = "#c51b7d",
    "Probably Increasing" = "#e9a3c9",
    "No Significant Trend" = "#b5b5b5",
    "Stable" = "#6f6f6f",
    "Probably Decreasing" = "#a1d76a",
    "Decreasing" = "#4d9221",
    "Not calculated" = HOLLOW_COLOUR
  )
  if (is_palette(colours)) {
    defaults[c(1, 2, 5, 6)] <- palette_colours(colours, 4, call = call)
    return(defaults)
  }
  replace_colours(defaults, colours, hollow = "Not calculated", call = call)
}

#' Light to dark blue by default, with non-detects hollow
#' @noRd
concentration_palette <- function(
  classes,
  colours = NULL,
  call = rlang::caller_env()
) {
  bands <- setdiff(classes, c(NON_DETECT, NO_RESULTS))
  ramp <- concentration_ramp(colours, length(bands), call = call)
  if (length(ramp) != length(bands)) {
    ramp <- grDevices::colorRampPalette(ramp, alpha = TRUE)(length(bands)) |>
      as_colours()
  }
  palette <- c(
    rlang::set_names(HOLLOW_COLOUR, NON_DETECT),
    rlang::set_names(ramp, bands),
    if (NO_RESULTS %in% classes) {
      rlang::set_names(NO_RESULTS_COLOUR, NO_RESULTS)
    }
  )
  if (is_named(colours)) {
    palette <- replace_colours(palette, colours, call = call)
  }
  palette
}

#' Colours from low to high, as many as `n` where they come from a palette
#' @noRd
concentration_ramp <- function(colours, n, call = rlang::caller_env()) {
  if (is_palette(colours)) {
    ramp <- palette_colours(colours, n, call = call)
    # The darker end marks the higher results.
    if (lightness(ramp[[1]]) <= lightness(ramp[[length(ramp)]])) {
      ramp <- rev(ramp)
    }
    return(ramp)
  }
  if (is.null(colours) || is_named(colours)) {
    return(c("#84b9f3", "#257de0", "#0e3d7e"))
  }
  ramp <- as_colours(colours, call = call)
  if (length(ramp) < 2 && n > 1) {
    cli::cli_abort(
      "{.arg colours} needs at least two colours, for low and high results.",
      call = call
    )
  }
  ramp
}

#' Replace the colours named, or all but the hollow class where none are
#' @noRd
replace_colours <- function(
  defaults,
  colours,
  hollow = NULL,
  call = rlang::caller_env()
) {
  if (is.null(colours)) {
    return(defaults)
  }
  colours <- as_colours(colours, call = call)

  if (!is_named(colours)) {
    classes <- setdiff(names(defaults), hollow)
    if (length(colours) != length(classes)) {
      cli::cli_abort(
        c(
          "{.arg colours} is unnamed, so it must hold {length(classes)}
           colours, not {length(colours)}.",
          "i" = "The order is {.val {classes}}.",
          "i" = "Name them instead to set only some."
        ),
        call = call
      )
    }
    names(colours) <- classes
  }

  unknown <- setdiff(names(colours), names(defaults))
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "Unknown name{?s} in {.arg colours}: {.val {unknown}}.",
        "i" = "Choose from {.val {names(defaults)}}."
      ),
      call = call
    )
  }
  defaults[names(colours)] <- colours
  defaults
}

#' @noRd
is_named <- function(colours) {
  length(colours) > 0 && rlang::is_named(colours)
}

#' Is this the name of a palette, rather than colours?
#' @noRd
is_palette <- function(colours) {
  if (!rlang::is_string(colours) || is_named(colours)) {
    return(FALSE)
  }
  # "magenta" is a colour, "Magenta" a palette.
  palettes <- c(grDevices::palette.pals(), grDevices::hcl.pals())
  colours %in% palettes ||
    (!is_colour(colours) && palette_key(colours) %in% palette_key(palettes))
}

#' Palette names match whatever their case and spacing, as in grDevices
#' @noRd
palette_key <- function(x) gsub("[^a-z0-9]", "", tolower(x))

#' Take colours from a palette in grDevices
#' @noRd
palette_colours <- function(name, n, call = rlang::caller_env()) {
  fixed <- match(palette_key(name), palette_key(grDevices::palette.pals()))
  if (!is.na(fixed)) {
    colours <- unname(
      grDevices::palette.colors(palette = grDevices::palette.pals()[[fixed]])
    )
    if (n > length(colours)) {
      cli::cli_abort(
        "Palette {.val {name}} has {length(colours)} colours, but {n} are
         needed.",
        call = call
      )
    }
    return(colours[seq_len(n)])
  }

  # Near-white shades would look like hollow points.
  colours <- grDevices::hcl.colors(101, name)
  colours <- colours[lightness(colours) <= 0.9]
  colours[round(seq(1, length(colours), length.out = n))]
}

#' @noRd
is_colour <- function(x) {
  purrr::map_lgl(x, \(colour) {
    !is.na(colour) &&
      !inherits(try(grDevices::col2rgb(colour), silent = TRUE), "try-error")
  })
}

#' Hex codes, as a browser does not know every R colour name
#' @noRd
as_colours <- function(colours, call = rlang::caller_env()) {
  colours <- unlist(colours)
  if (!is.character(colours) || length(colours) == 0) {
    cli::cli_abort(
      "{.arg colours} must be a palette name or a vector of colours.",
      call = call
    )
  }
  bad <- unique(colours[!is_colour(colours)])
  if (length(bad) > 0) {
    cli::cli_abort(
      c(
        "Not a colour{?/s} or palette{?/s}: {.val {bad}}.",
        "i" = "See {.fn grDevices::hcl.pals} and {.fn grDevices::palette.pals}
               for palette names."
      ),
      call = call
    )
  }
  rgba <- grDevices::col2rgb(colours, alpha = TRUE)
  hex <- grDevices::rgb(
    rgba[1, ], rgba[2, ], rgba[3, ], rgba[4, ],
    maxColorValue = 255
  )
  rlang::set_names(sub("^(#.{6})FF$", "\\1", hex), names(colours))
}

#' How light colours look, from 0 for black to 1 for white
#' @noRd
lightness <- function(colours) {
  unname(colSums(grDevices::col2rgb(colours) * c(0.299, 0.587, 0.114)) / 255)
}
