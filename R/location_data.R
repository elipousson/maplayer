#' Get data for a location or filter data to a location
#'
#' `location_data()` returns the features of a dataset that fall within a
#' location (optionally adjusted by `dist`, `diag_ratio`, and `asp`) as a `sf`
#' object. It wraps [getdata::get_location_data()], so `data` can be a `sf`
#' object, or a key (a dataset name, file path, or URL) that is looked up and
#' read. Use it when you need to fetch new data. It runs when it is called, so
#' it cannot use the data of the plot.
#'
#' `in_location()` returns a function to pass to the `data` argument of any
#' layer, including layers from other packages. ggplot2 applies the function
#' to the data inherited from [ggplot2::ggplot()] when the plot is built, so the
#' layer needs no copy of the data and cannot be given data that does not match
#' the plot. A character `location` (for example an address) is looked up once,
#' when `in_location()` is called, not each time the plot is built.
#'
#' Unlike [geom_sf_view()], which keeps the features in the view of the plot
#' (set once by [layer_neatline()]), these functions select features for a
#' location you name. By default features are filtered, not cropped
#' (`crop = FALSE`), so polygons that cross the edge of the location keep their
#' full geometry and bleed off the edge of the frame.
#'
#' @param data A `sf` object, or a key for [getdata::get_location_data()]: a
#'   dataset name, file path, or URL.
#' @param location A `sf`, `sfc`, or `bbox` object, or an address or place name
#'   (character).
#' @param crop If `TRUE`, crop the features to the location. If `FALSE` (the
#'   default), keep whole features that intersect it.
#' @param ... Additional parameters passed to [getdata::get_location_data()]
#'   (for example `package`, `fileext`, `from_crs`, or `crs`).
#' @inheritParams getdata::get_location_data
#' @return `location_data()` returns a `sf` object. `in_location()` returns a
#'   function with one argument, the data.
#' @seealso [layer_location_data()], [geom_sf_view()]
#' @family layer
#' @export
#' @examples
#' nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
#'
#' location_data(nc, location = nc[1, ], dist = 20000)
#'
#' ggplot2::ggplot(nc) +
#'   ggplot2::geom_sf() +
#'   ggplot2::geom_sf(
#'     data = in_location(nc[1, ], dist = 20000),
#'     fill = "gray50"
#'   )
location_data <- function(
  data = NULL,
  location = NULL,
  dist = getOption("maplayer.dist"),
  diag_ratio = getOption("maplayer.diag_ratio"),
  unit = getOption("maplayer.unit", default = "meter"),
  asp = getOption("maplayer.asp"),
  crop = FALSE,
  trim = FALSE,
  fn = NULL,
  ...
) {
  getdata::get_location_data(
    location = location,
    dist = dist,
    diag_ratio = diag_ratio,
    unit = unit,
    asp = asp,
    data = data,
    fn = fn,
    crop = crop,
    trim = trim,
    ...,
    class = "sf"
  )
}

#' @rdname location_data
#' @export
in_location <- function(
  location = NULL,
  dist = getOption("maplayer.dist"),
  diag_ratio = getOption("maplayer.diag_ratio"),
  unit = getOption("maplayer.unit", default = "meter"),
  asp = getOption("maplayer.asp"),
  crop = FALSE,
  trim = FALSE,
  fn = NULL,
  ...
) {
  # Look up an address once, not every time the plot is built
  location <- resolve_location(location)
  dots <- rlang::list2(...)

  function(data) {
    rlang::exec(
      location_data,
      data = data,
      location = location,
      dist = dist,
      diag_ratio = diag_ratio,
      unit = unit,
      asp = asp,
      crop = crop,
      trim = trim,
      fn = fn,
      !!!dots
    )
  }
}
