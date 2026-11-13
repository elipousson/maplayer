#' A coord_sf() that carries its view
#'
#' `coord_sf_view()` is [ggplot2::coord_sf()] with the view (limits, the CRS
#' they are specified in, and the bounding box they came from) stored as one
#' object, `coord$view`, that stats such as [StatSfView] read through
#' `get_coord_view()` instead of reaching into `coord$limits` and
#' `coord$default_crs`. The view is computed once, when the coord is built, from
#' `data`, `dist`, `diag_ratio`, `unit`, `asp`, `crs`, and `nudge` (see
#' [sfext::st_bbox_ext()]), so everything that needs the area can share it.
#'
#' Like any coord, a later call to [ggplot2::coord_sf()] (including the default
#' one added by [ggplot2::geom_sf()]) replaces it, so add it after the sf
#' layers.
#'
#' @inheritParams layer_neatline
#' @param ... Additional arguments passed to [ggplot2::coord_sf()].
#' @return A `CoordSfView` object (a [ggplot2::CoordSf] with a `view` field).
#' @examples
#' nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
#' coord <- coord_sf_view(nc[1, ], dist = 10000)
#' coord$view$bbox
#' @export
coord_sf_view <- function(
  data = NULL,
  dist = getOption("maplayer.dist"),
  diag_ratio = getOption("maplayer.diag_ratio"),
  unit = getOption("maplayer.unit", default = "meter"),
  asp = getOption("maplayer.asp"),
  crs = getOption("maplayer.crs"),
  nudge = getOption("maplayer.nudge"),
  xlim = NULL,
  ylim = NULL,
  expand = NULL,
  default_crs = NULL,
  ...
) {
  view <- new_sf_view(
    data = data,
    dist = dist,
    diag_ratio = diag_ratio,
    unit = unit,
    asp = asp,
    crs = crs,
    nudge = nudge,
    xlim = xlim,
    ylim = ylim,
    default_crs = default_crs
  )

  # coord_sf() pads the panel by 5% when expand = TRUE, so anything sized to the
  # view (a mask, a filtered layer) stops short of the frame. Only pad when
  # there are no limits to respect.
  expand <- expand %||% !view$has_limits

  coord <- ggplot2::coord_sf(
    xlim = view$xlim,
    ylim = view$ylim,
    expand = expand,
    crs = crs,
    default_crs = view$crs,
    # Suppress warning about coordinate system being replaced
    default = TRUE,
    ...
  )
  coord$view <- view
  class(coord) <- c("CoordSfView", class(coord))
  coord
}

#' Build a view: limits, the CRS they are in, and the bbox they came from
#' @noRd
new_sf_view <- function(
  data = NULL,
  dist = NULL,
  diag_ratio = NULL,
  unit = "meter",
  asp = NULL,
  crs = NULL,
  nudge = NULL,
  xlim = NULL,
  ylim = NULL,
  default_crs = NULL
) {
  lims <- set_xy_lims(data, dist, diag_ratio, unit, asp, crs, nudge, xlim, ylim)

  # Limits are read in the default CRS. When computed from data they are in the
  # CRS of the bbox, which can differ from the plot CRS (set by the first sf
  # layer), so declare it explicitly.
  view_crs <- default_crs %||% lims$crs

  bbox <- NULL
  if (!is.null(lims$xlim) && !is.null(lims$ylim)) {
    bbox <- sf::st_bbox(
      c(
        xmin = min(lims$xlim),
        ymin = min(lims$ylim),
        xmax = max(lims$xlim),
        ymax = max(lims$ylim)
      ),
      crs = view_crs %||% sf::NA_crs_
    )
  }

  structure(
    list(
      xlim = lims$xlim,
      ylim = lims$ylim,
      crs = view_crs,
      bbox = bbox,
      has_limits = !is.null(lims$xlim) || !is.null(lims$ylim)
    ),
    class = "maplayer_sf_view"
  )
}

#' Read the view from a coord
#'
#' Uses `coord$view` for a [coord_sf_view()] and falls back to the limits and
#' `default_crs` of any other coord.
#'
#' @return A list with `xlim`, `ylim` and `crs`.
#' @noRd
get_coord_view <- function(coord) {
  if (inherits(coord, "CoordSfView")) {
    return(coord$view[c("xlim", "ylim", "crs")])
  }

  list(
    xlim = coord$limits$x,
    ylim = coord$limits$y,
    crs = coord$default_crs
  )
}
