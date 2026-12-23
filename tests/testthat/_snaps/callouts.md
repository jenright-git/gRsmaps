# bad arguments are errors

    Code
      callouts(gRs::gRs_data)
    Condition
      Error in `callouts()`:
      ! `map` must be a map from one of the `map_*()` functions.
    Code
      callouts(mapgl::maplibre())
    Condition
      Error in `callouts()`:
      ! `map` must be a map from one of the `map_*()` functions.
    Code
      callouts(map, c("LOC_01", "LOC_99"))
    Condition
      Error in `callouts()`:
      ! `locations` not found on the map: "LOC_99".
    Code
      callouts(map, content = "table")
    Condition
      Error in `callouts()`:
      ! `content` must be one of "tooltip", "popup", or "chart", not "table".
    Code
      callouts(map, content = "chart")
    Condition
      Error in `callouts()`:
      ! The popups of `map` have no charts.
      i Use `map_trends()`, or `content = "popup"`.
    Code
      callouts(map, positions = list(LOC_99 = c(10, 10)))
    Condition
      Error in `callouts()`:
      ! `positions` not found on the map: "LOC_99".
    Code
      callouts(map, positions = list(LOC_01 = 10))
    Condition
      Error in `callouts()`:
      ! `positions` must be a list of two numbers for each location.
      i For example, `list("LOC_01" = c(60, 40))`.
    Code
      callouts(map, positions = list(c(10, 10)))
    Condition
      Error in `callouts()`:
      ! `positions` must be a list of two numbers for each location.
      i For example, `list("LOC_01" = c(60, 40))`.
    Code
      callouts(map, positions = c(LOC_01 = 10))
    Condition
      Error in `callouts()`:
      ! `positions` must be a list of two numbers for each location.
      i For example, `list("LOC_01" = c(60, 40))`.
    Code
      callouts(map, hidden = "yes")
    Condition
      Error in `callouts()`:
      ! `hidden` must be `TRUE` or `FALSE`.
    Code
      callouts(map, "LOC_01", hidden = TRUE)
    Condition
      Error in `callouts()`:
      ! `locations` cannot be used with `hidden = TRUE`.
      i Use `locations` to start with some callouts, or `hidden` to start with none.

