#' Package options
#'
#' Options used to set the default value of arguments that define the area of a
#' map. Set them with [options()], for example in a project `.Rprofile`, so
#' every layer and neatline in a script uses the same area without repeating
#' arguments. An argument passed to a function always takes precedence over the
#' option.
#'
#' @section Options:
#'
#' | Option | Default | Used by |
#' |:--|:--|:--|
#' | `maplayer.dist` | `NULL` | `dist` in [layer_neatline()], [layer_location_data()], [layer_location()], [layer_mask()], [geom_sf_location()], [geom_sf_mask()] |
#' | `maplayer.diag_ratio` | `NULL` | `diag_ratio` in the same functions |
#' | `maplayer.unit` | `"meter"` | `unit` in the same functions |
#' | `maplayer.asp` | `NULL` | `asp` in the same functions |
#' | `maplayer.crs` | `3857` | `crs` in the same functions and [layer_mapbox()] |
#' | `maplayer.from_crs` | `4326` | `from_crs` in [layer_location_data()] and [location_data()]: the CRS of the location when it is not an `sf` object |
#' | `maplayer.nudge` | `NULL` | `nudge` in [layer_neatline()]: passed to [sfext::st_bbox_ext()] to shift the area |
#' | `maplayer.data_package` | `NULL` | `pkg` in [layer_location_data()]: package with the dataset to use when `data` is a dataset name |
#' | `maplayer.data_fileext` | `"gpkg"` | `fileext` in [layer_location_data()]: file extension used for `data` that is a file or dataset name |
#'
#' @examples
#' op <- options(maplayer.dist = 5000, maplayer.unit = "meter")
#' getOption("maplayer.dist")
#' options(op)
#' @name maplayer-options
NULL
