# Colours for map_locations(), in the order they are assigned.
LOCATION_COLOURS <- c(
  "#257de0", "#f47230", "#00b894", "#f2a600",
  "#ee7fac", "#008a17", "#6a4ce2", "#ec4647"
)

HOLLOW_COLOUR <- "#ffffff"

#' @noRd
exceedance_palette <- function() {
  c(
    "Exceeds guideline" = "#dc3c3d",
    "LOR above guideline" = "#fbb315",
    "Within guideline" = "#257de0",
    "No guideline" = "#9c9c9c",
    "No results" = HOLLOW_COLOUR
  )
}

# The pink-to-green of gRs::mann_kendall_heatmap(), darkened to read as points.
#' @noRd
trend_palette <- function() {
  c(
    "Increasing" = "#c51b7d",
    "Probably Increasing" = "#e9a3c9",
    "No Significant Trend" = "#b5b5b5",
    "Stable" = "#6f6f6f",
    "Probably Decreasing" = "#a1d76a",
    "Decreasing" = "#4d9221",
    "Not calculated" = HOLLOW_COLOUR
  )
}

#' Light to dark blue, with non-detects hollow
#' @noRd
concentration_palette <- function(classes) {
  bands <- setdiff(classes, NON_DETECT)
  ramp <- grDevices::colorRampPalette(c("#84b9f3", "#257de0", "#0e3d7e"))
  c(
    rlang::set_names(HOLLOW_COLOUR, NON_DETECT),
    rlang::set_names(ramp(length(bands)), bands)
  )
}
