# TODO

## Known bugs

Found while building the visual baselines in `dev/visual-tests/`. Each was
present in the code before the 0.2.0 changes.

- [ ] `layer_frame(style = "square")` errors when the data is inherited from
  `ggplot()` (`data = NULL`): "`layer_data()` must return a <data.frame>".
  Passing `data = nc` works, and `style = "rect"` works with inherited data.
  Repro: `ggplot(nc) + geom_sf() + layer_frame(style = "square")`
- [ ] `layer_count(show_data = TRUE)` errors ("EXPR must be a length 1 vector",
  from `sfext::read_sf_ext()`) when `data` is an `sfc` such as the output of
  `sf::st_sample()`. It works with an `sf` object, so either convert with
  `sf::st_as_sf()` or document the requirement.
  Repro: `layer_count(data = sf::st_sample(nc, 75), location = nc, show_data = TRUE)`
- [ ] `theme_margin(margin = 20)` errors ("object is not coercible to a unit")
  because `sfext::get_margin()` does not accept a bare number. Decide whether
  numeric margins should be supported or documented as unsupported. A named
  style such as `margin = "wide"` works.
- [ ] `dist` and `diag_ratio` give different ground distances depending on the
  CRS of the data, and `layer_location_data()` and `layer_neatline()` can
  disagree for the same location.
  - `layer_neatline()` runs `sfext::st_bbox_ext()` in the data's CRS
    (`crs = NULL`). `layer_location_data()` goes through
    `getdata::get_location_data()`, which uses `from_crs` (default 4326).
  - Measured margin added per side for `dist = 20000` m (location = Ashe County,
    `unit = "meter"`):

    | Data CRS | neatline | location_data |
    |---|---|---|
    | NAD27 / EPSG:3857 | 16.1 km | 16.1 km |
    | UTM 17N (32617) | 20.0 km | 19.8 km |
    | EPSG:5070 | 20.1 km | 17.4 km |
    | EPSG:2264 (feet) | 19.9 km | 19.5 km |

  - Lon/lat and 3857 data are buffered in Web Mercator meters, so "20 km" is
    really about 16 km at this latitude. Projected CRSs get about 20 km.
  - With 5070 data the neatline margin is 20.1 km and the data margin is 17.4
    km (`diag_ratio = 0.25`: 14.9 km vs 12.2 km). Probable cause: the two
    bounding boxes are axis-aligned in different CRSs and the routes size the
    buffer differently.
  - Idea: compute the area once in one CRS and share it between the data
    filter and the neatline (fits the planned stat-based approach).
  - Repro: compare `sfext::st_bbox_ext(loc, dist = 20000, unit = "meter", crs = NULL)`
    with `crs = 4326` for `loc` in several CRSs, measuring the margin as the
    geodesic distance between bbox edge midpoints.
- [ ] `sfext::st_bbox_ext()` with `diag_ratio` and `unit = "meter"` on data in a
  CRS with feet units (e.g. EPSG:2264) gives a margin about 3.3 times too large
  (49 km instead of 14.9 km for `diag_ratio = 0.25`). It affects both
  `crs = NULL` and `crs = 4326`. With `unit = NULL` the result is correct, and
  `dist` with `unit = "meter"` is fine. Likely an `sfext` bug to report there;
  not traced to a specific line yet.
  Repro: `sfext::st_bbox_ext(sf::st_transform(nc, 2264)[1, ], diag_ratio = 0.25, unit = "meter")`
- [ ] `sfext::st_erase()` errors ("Assigned data `value` must be compatible with
  existing data ... Can't recycle input of size 2 to size 1") when `y` fully
  covers `x` and `x` is a tibble-backed `sf`, so the result of the erase is
  empty. It surfaces as a "Computation failed in `stat_sf_mask()`" warning and
  a dropped layer for `geom_sf_mask(data = nc, mask = nc[1, ])` (data covering
  the whole mask), and is the same call `layer_mask()` makes. Found while
  testing edge cases for the stat refactor; probably an `sfext` bug to report.
  Repro: `sfext::st_erase(x = nc[1, ], y = sf::st_sf(geometry = sf::st_geometry(nc)))`

## Deprecation and supersession candidates (running list)

Context: maintainer is the only known user and is open to breaking changes, so
"remove" is a valid outcome, not only "deprecate". Usage counts come from one
real pipeline (`inspirearea`, `R/`, `dev/`, `_targets.R`; calls, not unique
sites) and are a sample, not proof of non-use. Add to this list as the
stat/helper design (`StatSfView`, `in_location()`, `location_data()`) lands.

### Likely superseded once the view/filter design is built

- [ ] `make_layer_map()`, `make_mapbox_map()` (12 and 13 calls in the pipeline).
  Added to keep `data`, `dist`, `unit` and `asp` consistent across a plot. If
  layers read the view from one coord/neatline call, these shrink to a few lines
  of `ggplot() + layers + layer_neatline()`. Supersede, keep as thin wrappers
  until the new path is proven.
- [ ] Consider (later): have `layer_mapbox()` read its area from the neatline's
  coord limits when `data` is `NULL`, so `make_mapbox_map()` computes the area
  once instead of passing `data`, `dist`, `diag_ratio`, `unit` and `asp` to both
  `layer_mapbox()` and `layer_neatline()`. Checked: it would not change the map
  (both call `st_bbox_ext(crs = 3857)` with the same arguments, max difference
  0), so this is only a cleanup that removes the chance of the two drifting
  apart. Changes how `layer_mapbox()` gets its area; test against the two
  Mapbox visual cases.
- [x] `layer_location_data()` duplicate spellings `package`/`pkg` and
  `fileext`/`filetype`: done in 0.2.0 (`package` and `filetype` deprecated,
  matching `getdata::get_location_data()`).
- [ ] `layer_location_data()` args `layer_fn`, `trim`, `smooth_params`,
  `shadow_params`, `basemap`, `label_col`. The `fn =` hook is used in the
  pipeline and must survive (as a transform hook in the new helpers).
- [x] `layer_location_data(crop = )` (done in 0.2.0): keep the arg but make the default
  `FALSE`; filtering, not cropping, is the common case (pipeline uses
  `crop = FALSE` far more than `TRUE`).
- [ ] `layer_mask()`, `set_mask()`: superseded by `geom_sf_mask()` /
  `stat_sf_mask()` (already delegates).

### Zero uses in the pipeline; replaceable by a few lines of other functions

- [ ] `theme_grid()`: just `theme(panel.grid = element_blank())`, and its
  `if (hide_grid || !grid)` condition looks wrong (the `grid = TRUE` branch is
  unreachable with `hide_grid = TRUE`). Used internally by `layer_neatline()`;
  inline it there and drop the export.
- [ ] `theme_text()`, `theme_margin()` (0 uses). `theme_legend()` (2) and
  `theme_sf_axis()` (1) are used. Candidates to remove or supersede with plain
  `theme()` calls; keep `theme_legend()` (inset legend positioning is real
  logic) and `theme_sf_axis()` (used by `layer_neatline()`).
- [ ] `layer_neatline()` pass-through args for individual theme elements
  (`axis.title`, `axis.text`, `axis.ticks`, `axis.line`, `panel.*`,
  `plot.*`, `default_plot_margin`): anything beyond `color`, `linewidth`,
  `linetype`, `bgcolor` could be `+ theme(...)`. Deprecate the pass-throughs.
- [ ] `layer_arrow()` (0 uses): a data-wrangling shim over
  `geom_segment()`/`ggarchery`/`ggforce` that converts `from`/`to` with
  `sfext::as_xy()`; a few lines in user code.
- [ ] `layer_repel()`, `layer_marked()`, `layer_icon()`, `geom_sf_icon()`,
  `layer_image_path()`: thin wrappers over external geoms (ggrepel, ggforce,
  ggimage-style). 0 uses. Candidates to remove, or fold into the `geom =`
  option of `layer_location_data()`/`layer_labelled()`.
- [ ] `layer_markers()`/`layer_numbers()`, `make_markers()`, `layer_count()`,
  `layer_grouped()`, `layer_scaled()`, `layer_frame()`/`make_frame()` (all 0
  uses). Each has a known bug in TODO "Known bugs" above or just needs more
  maintenance than they likely earn. Keep only if there is a use planned.
- [ ] `layer_inset()`, `make_inset_map()`, `stamp_inset_img()`, plus
  `make_location_map()`, `make_atlas()`, `make_social_map()`,
  `make_image_map()` (0 uses; ~340 lines in `make_location_map.R` alone). The
  pipeline has its own `make_*_map()` helpers. Strong remove/supersede
  candidates, but check whether other projects use them first.
- [ ] `geom_sf_text_ext()`, `geom_sf_label_ext()` (0 uses): the pipeline calls
  `geom_sf_text()`/`geom_sf_label()` directly.
- [ ] `scale_group_data()`, `group_data_pal()`, `get_group_data_pal_scale()`:
  0 uses; only `layer_grouped()` depends on them. Remove together with it.
- [ ] `make_basemap()` (renamed to `set_basemap()` in 0.1.0.9002, still
  exported), `set_neatline()`.

### Reexports (check before deleting; users may rely on them)

- [x] (done in 0.2.0) `ggplot`, `aes`, `margin`, `guides`, `geom_sf`, `geom_sf_text`,
  `geom_sf_label`, `get_last_plot`: all are plain ggplot2 reexports. The
  pipeline calls them, but via its own ggplot2 attach. Consider dropping the
  reexports and keeping only `ggsave_ext`, `map_ggsave_ext`, `ggsave_social`
  (papersize; `ggsave_ext` used 3 times).

### Seem fine / keep

- `layer_location_data()` (14), `layer_neatline()` (5), `layer_labelled()` (4),
  `layer_location()` (2), `layer_mapbox()` (2), `labs_ext()` (1),
  `theme_legend()` (2), `theme_sf_axis()` (1), `geom_sf_mask()`,
  `geom_sf_location()`.
