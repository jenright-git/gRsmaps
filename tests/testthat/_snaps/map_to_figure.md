# arguments that cannot make a figure are errors

    Code
      map_to_figure(gRs::gRs_data, "map.png")
    Condition
      Error in `map_to_figure()`:
      ! `map` must be a map from one of the `map_*()` functions.
    Code
      map_to_figure(map, "map.docx")
    Condition
      Error in `map_to_figure()`:
      ! `save_path` must end in ".png" or ".pdf".
    Code
      map_to_figure(map, c("a.png", "b.png"))
    Condition
      Error in `map_to_figure()`:
      ! `save_path` must be a single file path.
    Code
      map_to_figure(map, "no-such-folder/map.png")
    Condition
      Error in `map_to_figure()`:
      ! The folder 'no-such-folder' does not exist.
    Code
      map_to_figure(map, "map.png", width = 0)
    Condition
      Error in `map_to_figure()`:
      ! `width` must be a single positive number.
    Code
      map_to_figure(map, "map.png", dpi = "high")
    Condition
      Error in `map_to_figure()`:
      ! `dpi` must be a single positive number.
    Code
      map_to_figure(map, "map.png", units = "px")
    Condition
      Error in `map_to_figure()`:
      ! `units` must be one of "cm", "mm", or "in", not "px".

# maps with a slider are not saved

    Code
      map_to_figure(map, "map.png")
    Condition
      Error in `map_to_figure()`:
      ! A map with a slider cannot be saved, as the figure would not say which round it shows.
      i Map one round with `map_concentrations(round = )`.

