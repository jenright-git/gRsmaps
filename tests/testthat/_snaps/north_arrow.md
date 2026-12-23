# bad arguments are errors

    Code
      north_arrow(gRs::gRs_data)
    Condition
      Error in `north_arrow()`:
      ! `map` must be a map from one of the `map_*()` functions.
    Code
      north_arrow(map, "middle")
    Condition
      Error in `north_arrow()`:
      ! `position` must be one of "top-right", "top-left", "bottom-right", or "bottom-left", not "middle".
    Code
      north_arrow(map, size = -1)
    Condition
      Error in `north_arrow()`:
      ! `size` must be a single positive number.

