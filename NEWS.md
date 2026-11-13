# maplayer 0.2.0

- Add `geom_sf_mask()`/`stat_sf_mask()` and `geom_sf_location()`/`stat_sf_location()`, with the exported ggproto objects `StatSfMask`, `GeomSfMask`, and `StatSfLocation`. They extend `StatSf`/`GeomSf` following the ggplot2 extension guide, so the mask and location subset are computed at build time from the layer's (possibly inherited) data. `layer_mask()` now delegates to `geom_sf_mask()`.
- Add `geom_sf_view()`/`stat_sf_view()` and the `StatSfView` ggproto object. The stat reads the limits set by `coord_sf()` (e.g. from `layer_neatline()`) when the plot is built and keeps only the features of a layer that intersect that view, so data outside the frame is not written to PDF or SVG output and the view only has to be set once. Features keep their whole geometry by default (`clip = FALSE`) so polygons bleed off the frame; `clip = TRUE` crops to the view. Add `layer_neatline()` after the sf layers, as with `geom_sf()`.
- Add `coord_sf_view()` and the `CoordSfView` class: a `coord_sf()` that stores its view (limits, the CRS they are in, and the source bbox) as `coord$view`, computed once when the coord is built. `layer_neatline()` now returns it and `StatSfView`/`StatSfViewCoordinates` read the view from it (other coords still work through their limits). A later `coord_sf()`, including the one `geom_sf()` adds, still replaces it, so `layer_neatline()` must come after the sf layers.
- Fix `StatSfView` failing with "Loop 0 is not valid" for lon/lat data: the view polygon had duplicate vertices at its corners.
- Add `location_data()` and `in_location()`. `location_data()` returns the features of a dataset (an `sf` object or a dataset name, file, or URL) within a location. `in_location()` returns a function for the `data` argument of any layer, so layers from other packages can inherit the plot's data and be filtered to a location without repeating the data. Both filter by default (`crop = FALSE`). `layer_location_data()` now uses them; its behavior is unchanged.
- **Breaking:** `layer_location_data()` and `geom_sf_location()` now default to `crop = FALSE`, so features that cross the edge of the location keep their whole geometry and bleed off the frame instead of ending in a cropped edge line. Use `crop = TRUE` for the previous behavior.
- Add `StatSfViewCoordinates`, a version of `ggplot2::StatSfCoordinates` that only keeps features in view. `layer_labelled()` uses it for the "text", "sf_text", "label" and "sf_label" geoms, so labels outside the frame are no longer drawn or written to vector output.
- Breaking: stop reexporting `ggplot()`, `aes()`, `margin()`, `guides()`, `geom_sf()`, `geom_sf_text()`, `geom_sf_label()` and `get_last_plot()` from ggplot2. Attach ggplot2 with `library(ggplot2)`. `ggsave_ext()`, `map_ggsave_ext()` and `ggsave_social()` from papersize are still reexported.
- Document the `maplayer.*` options in `?maplayer-options`.
- Deprecate the `bgcolor`, `linewidth`, `linetype`, `hide_grid`, and `label_axes` arguments of `make_mapbox_map()`; pass `neatline = layer_neatline(...)` instead. `color` and `expand` remain.
- Deprecate `layer_location_data(package)` and `layer_location_data(filetype)` in favor of `pkg` and `fileext`, matching the argument names of `getdata::get_location_data()`. (`filetype` was never used because `fileext` has a default.)
- `theme_text()`, `theme_margin()`, and `theme_legend()` now apply `method = "update"` and `method = "replace"` correctly (using `get_theme()` and `set_theme()`); previously both were silently ineffective. The theme tests no longer rely on brittle S7 print snapshots.
- `layer_neatline()` now declares the CRS of its limits with `default_crs` (new argument, defaults to the CRS of the bounding box the limits are computed from). Previously the limits were read in the plot's CRS, which is set by the first sf layer, so a neatline for data in a different CRS (e.g. `ggplot() + layer_location_data(data = nc) + layer_neatline(data = nc[1, ])`, which is how the `layer_neatline()` examples were written) silently produced a blank or wildly mis-scaled map.
- **Breaking:** `layer_neatline()` (and `layer_mask(neatline = TRUE)`) now default to `expand = NULL`, which does not pad the panel when limits are set from `data`, `dist`, `xlim`, or `ylim`. `coord_sf()` pads the panel by 5% by default, which left a gap between a mask (or any layer sized to the limits) and the frame and axes. Pass `expand = TRUE` to restore the padding. The plot margin is only zeroed when `expand = FALSE` is passed explicitly.
- Require `R (>= 4.1.0)` (was `>= 2.10`, which the package's dependencies never allowed) and exclude `dev/` from the build.

- Improve `labs_ext()` handling of blank values, drop `use_md` feature, and add new `source_note` argument.
- Rename `theme_sf_axes()` to `theme_sf_axis()` and fix handling of axis.text.x and axis.text.y theme elements. (2024-02-21)
- Update `map_icons` with [temaki v5.7.0](https://github.com/rapideditor/temaki/releases/tag/v5.7.0) (2024-02-21)
- Update `map_icons` with [temaki v5.9.0](https://github.com/rapideditor/temaki/releases/tag/v5.9.0) (2024-09-06)
- Require `ggplot2 (>= 4.0.0)` and finish adapting the package to ggplot2 4.0, including its S7-based theme and scale objects. `is_ggplot()` replaces the deprecated `is.ggplot()`, and `get_last_plot()` replaces `last_plot()` in reexports. `theme_text()`, `theme_margin()`, and `theme_legend()` continue to use `ggplot2::theme_set()`/`theme_update()`/`theme_replace()` (rather than the newer `set_theme()`/`update_theme()`/`replace_theme()`) for their `method` argument; note `method = "update"`/`"replace"` still don't apply the constructed theme correctly and `method = "set"` (the default) remains recommended.
- Fix `geom_sf_label_ext()` erroring on every call due to a missing `face` argument, and passing `face` instead of `fontface` on to `ggplot2::geom_sf_label()`.
- Fix `labs_ext()`/internal `gg_labs()` dropping the caption entirely when `source_note` was supplied without an existing `caption`.
- Fix `layer_grouped()` erroring on multi-row `sf` data (a vectorized geometry-type check), on any additional arguments passed through `...` (a `!!!`-splicing bug), and on `palette` use (wrong argument name passed to `scale_group_data()`).
- Fix `scale_group_data()` erroring under ggplot2 4.0 due to a `scale_fill_discrete(type = <Scale object>)` pattern no longer supported by ggplot2's new S7 scales.
- Fix internal `aes_label()` erroring when `mapping` is `NULL`, which broke the default (no `mapping` supplied) use of `layer_labelled()`, `layer_repel()`, and `layer_count()`.
- Fix `layer_scaled()` erroring due to stale `{sfext}` column names and a call to a removed `sfext::as_dist_units()` signature.
- Fix `geom_sf_text_repel()` (used by `layer_repel()`) calling `ggrepel::geom_label_repel()` instead of `ggrepel::geom_text_repel()`.
- Fix missing `is_ggplot` import that broke the internal `check_ggplot()` helper.
- Add test coverage for previously untested functions, including `check_gg()`/`check_ggplot()`, `geom_sf_text_ext()`/`geom_sf_label_ext()`, `labs_ext()`, `layer_grouped()`, `layer_inset()`, `layer_labelled()`, `layer_repel()`, `layer_scaled()`, `scale_group_data()`/`group_data_pal()`, `set_basemap()`, internal ggplot2 utility helpers, and `map_icons`; update the `theme_ext` test snapshot for ggplot2 4.0's S7 theme elements.
- Fix `make_location_map()` erroring when `paper` was supplied, due to a `papersize::get_paper()` argument rename (`paper` -> `name`).
- Fix `make_social_map()` erroring for non-Mapbox `geom` values because a `bbox` object was passed directly to `layer_location_data()` instead of being converted to `sf` first.
- Add test coverage for `layer_image_path()`, `layer_mapbox()` (access-token error path), `make_atlas()`, `make_location_map()`, `make_layer_map()`, `make_social_map()`, `make_mapbox_map()` (access-token error path), `make_inset_map()`, and `stamp_inset_img()`, now that all `Suggests` packages are installed; overall test coverage is now ~76%.
- Add `exiftoolr` to Suggests and fix `make_image_map()`, which errored due to `filenamr::read_exif()` no longer supporting a `geometry` argument (now converted to `sf` with `sfext::df_to_sf()`) and due to passing a raw `bbox` object as `location` to `make_location_map()` instead of converting it to `sf` first. Add test coverage for `make_image_map()`; overall test coverage is now ~78%.
- Add test coverage for `save = TRUE` in `make_layer_map()`/`make_location_map()`/`make_social_map()`/`make_atlas()`, now that the underlying `papersize::ggsave_ext()`/`ggsave_social()`/`map_ggsave_ext()` file-path handling has been fixed upstream; `make_atlas.R` reaches 100% test coverage.
- Replace the deprecated `label.size` argument of `geom_label()`/`geom_sf_label()` with `linewidth` in `layer_numbers()`. Also fix the internal `modify_fn_params()` helper (used by `layer_location_data()` to build every geom call) to drop any target-function formal whose default is the `lifecycle::deprecated()` sentinel instead of forwarding it unevaluated, which had been silently re-triggering the `label.size` deprecation warning on every `"label"`/`"sf_label"` geom call, including via `layer_numbers()`, `layer_markers()`, `layer_labelled()`, and `make_image_map()`, even when `label.size` was never referenced.

## 0.1.0.9003 (2023-08-25)

- Add `make_mapbox_map()` function and fix outstanding issues `make_layer_map()` helper.
- Add `{ggtext}` to Suggests (supporting new `use_md` parameter for `labs_ext()`)
- Add `{lwgeom}` to Suggests (avoiding error that popped up for `layer_count()`)
- Add `alpha` as a fixed aesthetic parameter for `layer_location()`
- Add `ggplot2::geom_sf_text` and `ggplot2::geom_sf_label` to re-exports
- Update `map_icons` with [temaki v5.4.0](https://github.com/rapideditor/temaki/releases/tag/v5.4.0)

# maplayer 0.1.0.9002 (2023-05-05)

- Add lower-level `make_layer_map()` helper for `make_location_map()`.
- Rename `make_basemap()` to `set_basemap()`

# maplayer 0.1.0.9001 (2023-04-10)

* Add `layer_arrow()`.
* Add default filetype ("gpkg") to `layer_location_data()`.
* Rename `null.ok` parameter to `allow_null`.
* Add `ggplot2::geom_sf()` to re-exports.
* Update `map_icons` with [maki v8.0.1](https://github.com/mapbox/maki/releases/tag/v8.0.1) and [temaki v5.3.0](https://github.com/rapideditor/temaki/releases/tag/v5.3.0).
* Add `{papersize}` and `{cliExtras}` to Imports.
* Remove `ggsave_ext()`, `map_ggsave_ext()`, and `ggsave_social()` from package functions but add to reexports from papersize.
* Drop `{purrr}` from Imports and adopt rlang equivalents from `standalone-purrr.R`.

# maplayer 0.1.0.9000 (2022-10-13)

- First version for package!
