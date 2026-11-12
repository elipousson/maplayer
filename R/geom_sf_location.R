#' Draw only the sf features that fall within a location
#'
#' `geom_sf_location()` and `stat_sf_location()` subset the features in a layer
#' to a location, using [getdata::get_location_data()]. Features are selected
#' (and optionally cropped or trimmed) at render time, so the layer works with
#' data inherited from [ggplot2::ggplot()] and the same data can be drawn
#' with different locations in different layers.
#'
#' @inheritParams ggplot2::geom_sf
#' @param location A `sf`, `sfc`, or `bbox` object, or an address or location
#'   name accepted by [getdata::get_location_data()].
#' @inheritParams getdata::get_location_data
#' @param crop If `TRUE`, crop the features to the location. If `FALSE` (the
#'   default), keep whole features that intersect it.
#' @param crs Coordinate reference system used for the adjusted location. The
#'   default `NULL` keeps the CRS of the layer data.
#' @param ... Other arguments passed on to [ggplot2::layer_sf()] as aesthetics
#'   or parameters.
#' @return A list with a ggplot2 layer and a [ggplot2::coord_sf()] default, as
#'   returned by [ggplot2::geom_sf()].
#' @seealso [layer_location_data()]
#' @family geom
#' @export
#' @examples
#' nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
#'
#' ggplot2::ggplot(nc) +
#'   ggplot2::geom_sf() +
#'   geom_sf_location(location = nc[1, ], dist = 20000, fill = "gray50")
geom_sf_location <- function(
  mapping = ggplot2::aes(),
  data = NULL,
  stat = StatSfLocation,
  position = "identity",
  ...,
  location = NULL,
  dist = getOption("maplayer.dist"),
  diag_ratio = getOption("maplayer.diag_ratio"),
  unit = getOption("maplayer.unit", default = "meter"),
  asp = getOption("maplayer.asp"),
  crop = FALSE,
  trim = FALSE,
  crs = NULL,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  new_sf_layer(
    geom = ggplot2::GeomSf,
    stat = stat,
    mapping = mapping,
    data = data,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = rlang::list2(
      location = resolve_location(location),
      dist = dist,
      diag_ratio = diag_ratio,
      unit = unit,
      asp = asp,
      crop = crop,
      trim = trim,
      crs = crs,
      na.rm = na.rm,
      ...
    )
  )
}

#' @rdname geom_sf_location
#' @param geom The geom used to draw the selected features; defaults to
#'   `"sf"`.
#' @export
stat_sf_location <- function(
  mapping = ggplot2::aes(),
  data = NULL,
  geom = ggplot2::GeomSf,
  position = "identity",
  ...,
  location = NULL,
  dist = getOption("maplayer.dist"),
  diag_ratio = getOption("maplayer.diag_ratio"),
  unit = getOption("maplayer.unit", default = "meter"),
  asp = getOption("maplayer.asp"),
  crop = FALSE,
  trim = FALSE,
  crs = NULL,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  new_sf_layer(
    geom = geom,
    stat = StatSfLocation,
    mapping = mapping,
    data = data,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = rlang::list2(
      location = resolve_location(location),
      dist = dist,
      diag_ratio = diag_ratio,
      unit = unit,
      asp = asp,
      crop = crop,
      trim = trim,
      crs = crs,
      na.rm = na.rm,
      ...
    )
  )
}

#' @rdname maplayer-ggproto
#' @format NULL
#' @usage NULL
#' @export
StatSfLocation <- ggplot2::ggproto(
  "StatSfLocation",
  ggplot2::StatSf,
  setup_params = function(data, params) {
    check_location(params$location)
    params
  },
  compute_panel = function(
    self,
    data,
    scales,
    coord,
    location = NULL,
    dist = NULL,
    diag_ratio = NULL,
    unit = "meter",
    asp = NULL,
    crop = FALSE,
    trim = FALSE,
    crs = NULL
  ) {
    location_data <- compute_sf_location(
      data,
      location = location,
      dist = dist,
      diag_ratio = diag_ratio,
      unit = unit,
      asp = asp,
      crop = crop,
      trim = trim,
      crs = crs
    )

    # No feature falls within the location
    if (nrow(location_data) == 0) {
      return(location_data)
    }

    ggplot2::ggproto_parent(ggplot2::StatSf, self)$compute_panel(
      location_data,
      scales,
      coord
    )
  }
)

#' Subset the sf features in a panel to a location
#'
#' Standalone compute function behind [StatSfLocation] so it can be tested
#' without building a plot. Returns zero rows if no feature falls within the
#' location.
#'
#' @param data A data frame with an sfc geometry column.
#' @noRd
compute_sf_location <- function(
  data,
  location = NULL,
  dist = NULL,
  diag_ratio = NULL,
  unit = "meter",
  asp = NULL,
  crop = FALSE,
  trim = FALSE,
  crs = NULL
) {
  if (is.null(location)) {
    return(data)
  }

  geom_col <- sf_column_name(data)
  data_sf <- sf::st_as_sf(data, sf_column_name = geom_col)

  location_sf <- getdata::get_location_data(
    location = location,
    dist = dist,
    diag_ratio = diag_ratio,
    unit = unit,
    asp = asp,
    data = data_sf,
    crop = crop,
    trim = trim,
    crs = crs %||% sf::st_crs(data[[geom_col]]),
    class = "sf"
  )

  if (nrow(location_sf) == 0) {
    return(data[0, , drop = FALSE])
  }

  location_data <- as.data.frame(location_sf)
  location_data[[geom_col]] <- sf::st_geometry(location_sf)
  location_data
}
