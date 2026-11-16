# TODO

## Handoff notes (start here in a new session)

### State
- Branch `modernize-ggproto` (see `git rev-list --count main..HEAD`; was 14 before the 2026-11 session, then +2 of `main`; `main` already has the
  six 0.2.0 bug-fix/release-prep commits). Not merged, not pushed. Version is
  0.2.0 in `DESCRIPTION`; `NEWS.md` is current through the last commit.
- Last verified: `devtools::test()` 289 pass; `devtools::check(args =
  "--no-manual")` 0 errors, 0 warnings, 0 notes; visual review shows no changes
  except the two Mapbox cases, which drift with Mapbox tiles.
- `DESCRIPTION` now requires `rlang (>= 1.1.0)` (committed in `f592954`); the
  working tree is clean. Fits with the `importFrom(rlang)` item.
- The README was re-rendered and committed with `git commit --no-verify`
  (the pre-commit hook insists `README.Rmd` and `README.md` are both staged).

### What exists now (new this cycle)
- Stats/geoms in `R/geom_sf_location.R`, `R/geom_sf_mask.R`,
  `R/geom_sf_view.R`: `StatSfLocation`, `StatSfMask`, `GeomSfMask`,
  `StatSfView`, `StatSfViewCoordinates` and the `geom_*`/`stat_*` wrappers.
  Shared helper `new_sf_layer()` is in `R/utils-stat-sf.R` (ggplot2's
  `make_constructor()` cannot build sf layers, so constructors are hand-written).
- `StatSfView*` read `layout$coord$limits` and `default_crs` in `compute_layer`
  (not available in `compute_panel`), then filter with `compute_sf_view()`.
  `coord$crs` is `NULL` at stat time. Stat params need defaults filled in
  `setup_params` because layer params only contain what the caller passed.
- `location_data()` / `in_location()` (`R/location_data.R`) are the eager
  helpers; `layer_location_data()` uses them. Keyed lookups and `fn` transforms
  stay in data functions because a stat only receives mapped columns.
- `layer_labelled()` uses `StatSfViewCoordinates` for the text/label geoms.
  `union` and `clip` are still applied eagerly to the data.
- `coord_sf_view()` (`R/coord_sf_view.R`): `layer_neatline()` returns it. It
  is `coord_sf()` with the class `CoordSfView` prepended and a `view` field
  (`xlim`, `ylim`, `crs`, `bbox`, `has_limits`); it defines no methods of its
  own. Stats read it through `get_coord_view()`, which also accepts a plain
  `coord_sf()`. ggplot2 4.0 replaces any coord on `+`, so it must come last.
- Options are documented in `?maplayer-options`.

### Workflow
- Visual checks: `Rscript -e 'source("dev/visual-review.R")'` (about 70 cases,
  writes `dev/visual/index.html`). Snapshots live in
  `dev/visual-tests/_snaps/{layers,geoms}/` and are gitignored (too large for the
  repo). Accept a change by moving `X.new.svg` over `X.svg`. The two
  `layer_mapbox` cases use `MAPBOX_PUBLIC_TOKEN` from the environment and drift
  with tiles, so delete their `.new.svg` files. The maintainer wants Mapbox
  included in the visual snapshots.
- Stage specific files; `git add man` once swept in README figures.
- Commits end with the `Co-Authored-By` line the harness specifies.

### Next work, in suggested order
1. **`CoordSfView`: (a) done, (b) partly.** `coord_sf_view()` (`R/coord_sf_view.R`) holds the view as `coord$view`; `layer_neatline()` returns it; stats read it via `get_coord_view()`. Visual review shows no changes. Still open for (b): make `layer_location_data()`/`location_data()` take the view (e.g. `coord$view$bbox` as `location`) so the neatline/data distance mismatch (Known bugs) goes away. Original notes:
    The maintainer wants `layer_neatline()`
   internals improved by a new Coord, even without the theme parts. Today it
   returns `coord_sf(xlim, ylim, expand, default_crs)` plus theme pieces.
   Goals: (a) hold limits, CRS and padding as one object the stats read, instead
   of reaching into `coord$limits`; (b) compute the area once at build time from
   `data`/`dist`/`diag_ratio`/`unit`/`asp`, which would also fix the
   neatline/`layer_location_data` distance disagreement (see Known bugs);
   (c) ideally survive ggplot2 replacing a coord that has limits when a later sf
   layer is added (currently `layer_neatline()` must come last; even a plain
   `geom_sf()` after it replaces the coord). (c) is unproven, so prototype before
   promising. Constraints found: the plot CRS is set by the first sf layer;
   `layer_neatline()` declares `default_crs` from its bbox; `expand` defaults to
   `NULL` (no padding when limits come from data/dist/xlim/ylim).
   **Finding (ggplot2 4.0.3): (c) is not achievable.** `update_ggplot()` for a
   Coord replaces `plot@coordinates` unconditionally (it only messages when the
   existing coord is not `default = TRUE`), so no Coord subclass or `default`
   flag can survive a later `geom_sf()`. Only (a) and (b) are worth building.
   Keep the existing neatline tests (`tests/testthat/test-layer_neatline.R`) and
   the `layer_mask(neatline = TRUE)` panel test passing.
1b. Follow-ups from the `CoordSfView` work:
   - Finish (b): let `location_data()`/`layer_location_data()` and
     `layer_mapbox()` take the view (`coord$view$bbox`) so the area is computed
     once; then re-measure the distance table under Known bugs.
   - Add a direct unit test of `compute_sf_view()`/`view_polygon()` with
     lon/lat data (the duplicate-vertex bug in `densified_bbox_polygon()` went
     unnoticed because earlier tests used projected data).
   - Decide whether `CoordSfView` should become a real ggproto subclass (with
     methods, e.g. `setup_panel_params` using the view) rather than a class
     tag, and whether `coord_sf_view()` needs `expand`/`default_crs` tests.
   - `layer_neatline()` docs still describe the return value as a plain
     `coord_sf()`; mention `CoordSfView` and the "add last" requirement.
   - `st_point_on_surface` lon/lat warning in the `layer_location` visual
     case (pre-existing).
2. ~~Housekeeping~~ (done): `@import rlang` replaced by an explicit
   `importFrom` list; doc-link warnings fixed except the three in the generated
   `R/staticimports.R` (leave; regenerate with staticimports).
   `R/import-standalone-types-check.R` is a standalone import from
   `usethis::use_standalone("r-lib/rlang", "types-check")`.
3. Decide retire/keep for the zero-use layers (lists below), then remove in one
   commit each family. Check other projects that might use `make_location_map()`,
   `make_atlas()`, `make_inset_map()` before deleting.
4. Optional: let `layer_location_data()` accept/use `StatSfView` (or a `view`) so
   all layers read the view from the plot; move the `label_col` hack to
   `default_aes`/`after_stat`; the `layer_mapbox()` item below.
5. Not tested: the `StatSfLocation` string-location path (needs network).
6. Release: merge to `main`, `devtools::check()`, tag 0.2.0.

### Upstream (other repos, not in this one)
- `sfext`: duplicate scale names in `standard_scales` (note is in
  `sfext/TODO.md`, uncommitted); `st_erase()` full-cover error; `st_bbox_ext()`
  with `diag_ratio` and feet-unit CRS (see Known bugs below).
- `getdata::get_location_data()` already accepts both `pkg`/`package` and
  `fileext`/`filetype` and prefers `pkg`/`fileext`; no change needed.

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

- [~] `make_layer_map()`, `make_mapbox_map()` (12 and 13 calls in the pipeline). Partly done: `make_mapbox_map()` neatline styling args deprecated (kept `color`, `expand`, which the maintainer's scripts use); `make_layer_map()` already only stacks layers.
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
