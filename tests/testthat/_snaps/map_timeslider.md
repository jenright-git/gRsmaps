# results that cannot be mapped together or over time are errors

    Code
      map_timeslider(rounds())
    Condition
      Error in `map_timeslider()`:
      ! One analyte can be mapped at a time, not 2.
      i Choose one with `filter_analyte`.
    Code
      map_timeslider(rounds(), "Lead")
    Condition
      Error in `map_timeslider()`:
      ! monitoring_round holds only one round with results, so there is nothing to slide through.
      i Use `map_concentrations()` to map a single round.
    Code
      map_timeslider(dplyr::mutate(rounds(), concentration = NA_real_), "Zinc")
    Condition
      Error in `map_timeslider()`:
      ! "Zinc" has no results to map.
    Code
      map_timeslider(rounds(), "Zinc", breaks = 5, continuous = TRUE)
    Condition
      Error in `map_timeslider()`:
      ! `breaks` splits the results into classes, so it cannot be used with `continuous = TRUE`.
    Code
      map_timeslider(rounds(), "Zinc", radius = 1:3)
    Condition
      Error in `map_timeslider()`:
      ! `radius` must be a single number.

