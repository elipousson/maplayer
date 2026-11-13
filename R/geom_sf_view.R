#' Draw only the sf features that fall within the view of the map
#'
#' `geom_sf_view()` and `stat_sf_view()` keep only the features of a layer that
#' intersect the view of the plot, so data that is outside the frame is not
#' drawn or written to the output. This matters for vector output (PDF or SVG),
#' where every feature in the layer is saved even if it is cropped by the plot
#' limits.
#'
#' The view is read from the limits of [ggplot2::coord_sf()] (for example, set
#' by [layer_neatline()]) when the plot is built, so the view only has to be
#' set once and every layer using `stat_sf_view()` agrees with it. If the plot
#' has no limits, the layer is drawn unchanged. Use `view` to set the area
#' for a single layer instead.
#'
#' Features are filtered by intersection and keep their full geometry by
#' default, so polygons that cross the edge of the view bleed off the edge of
#' the frame. Set `clip = TRUE` to crop the geometry to the view instead. The
#' cropped edge is then drawn as a line, so use a positive `margin` to keep
#' the cut outside the frame.
#'
#' @inheritParams ggplot2::geom_sf
#' @param view Optional `sf`, `sfc`, or `bbox` object that sets the view for
#'   this layer. The default `NULL` uses the limits of the coord.
#' @param margin Fraction of the width and height of the view to add on each
#'   side before selecting features. The default (0.05) matches the padding
#'   added by [ggplot2::coord_sf()] with `expand = TRUE`, so features visible
#'   in the padded panel are never dropped.
#' @param clip If `TRUE`, crop the geometry of the selected features to the
#'   view (plus `margin`). If `FALSE` (the default), keep whole features.
#' @param ... Other arguments passed on to [ggplot2::layer_sf()] as aesthetics
#'   or parameters.
#' @return A list with a ggplot2 layer and a [ggplot2::coord_sf()] default, as
#'   returned by [ggplot2::geom_sf()].
#' @seealso [layer_neatline()], [geom_sf_location()], [geom_sf_mask()]
#' @family geom
#' @export
#' @examples
#' nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
#'
#' ggplot2::ggplot(nc) +
#'   geom_sf_view() +
#'   layer_neatline(data = nc[1, ], dist = 20000)
geom_sf_view <- function(
  mapping = ggplot2::aes(),
  data = NULL,
  stat = StatSfView,
  position = "identity",
  ...,
  view = NULL,
  margin = 0.05,
  clip = FALSE,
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
      view = view,
      margin = margin,
      clip = clip,
      na.rm = na.rm,
      ...
    )
  )
}

#' @rdname geom_sf_view
#' @param geom The geom used to draw the selected features; defaults to
#'   [ggplot2::GeomSf]. Other geoms that accept `sf` data can be used.
#' @export
stat_sf_view <- function(
  mapping = ggplot2::aes(),
  data = NULL,
  geom = ggplot2::GeomSf,
  position = "identity",
  ...,
  view = NULL,
  margin = 0.05,
  clip = FALSE,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  new_sf_layer(
    geom = geom,
    stat = StatSfView,
    mapping = mapping,
    data = data,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = rlang::list2(
      view = view,
      margin = margin,
      clip = clip,
      na.rm = na.rm,
      ...
    )
  )
}

#' @rdname maplayer-ggproto
#' @format NULL
#' @usage NULL
#' @export
StatSfView <- ggplot2::ggproto(
  "StatSfView",
  ggplot2::StatSf,
  setup_params = function(data, params) {
    params$margin <- params$margin %||% 0.05
    params$clip <- params$clip %||% FALSE
    check_view(params$view)
    check_view_margin(params$margin)
    params
  },
  # The coord (and its limits) is only available at the layer level
  compute_layer = function(self, data, params, layout) {
    view <- get_coord_view(layout$coord)
    params$view_xlim <- view$xlim
    params$view_ylim <- view$ylim
    params$view_crs <- view$crs

    ggplot2::ggproto_parent(ggplot2::StatSf, self)$compute_layer(
      data,
      params,
      layout
    )
  },
  compute_panel = function(
    self,
    data,
    scales,
    coord,
    view = NULL,
    margin = 0.05,
    clip = FALSE,
    view_xlim = NULL,
    view_ylim = NULL,
    view_crs = NULL
  ) {
    view_data <- compute_sf_view(
      data,
      view = view,
      xlim = view_xlim,
      ylim = view_ylim,
      crs = view_crs,
      margin = margin,
      clip = clip
    )

    # No feature falls within the view
    if (nrow(view_data) == 0) {
      return(view_data)
    }

    ggplot2::ggproto_parent(ggplot2::StatSf, self)$compute_panel(
      view_data,
      scales,
      coord
    )
  }
)

#' @rdname maplayer-ggproto
#' @format NULL
#' @usage NULL
#' @export
StatSfViewCoordinates <- ggplot2::ggproto(
  "StatSfViewCoordinates",
  ggplot2::StatSfCoordinates,
  setup_params = function(data, params) {
    params$margin <- params$margin %||% 0.05
    params$clip <- params$clip %||% FALSE
    check_view(params$view)
    check_view_margin(params$margin)
    params
  },
  compute_layer = function(self, data, params, layout) {
    view <- get_coord_view(layout$coord)
    params$view_xlim <- view$xlim
    params$view_ylim <- view$ylim
    params$view_crs <- view$crs

    ggplot2::ggproto_parent(ggplot2::StatSfCoordinates, self)$compute_layer(
      data,
      params,
      layout
    )
  },
  compute_panel = function(
    self,
    data,
    scales,
    coord,
    fun.geometry = NULL,
    view = NULL,
    margin = 0.05,
    clip = FALSE,
    view_xlim = NULL,
    view_ylim = NULL,
    view_crs = NULL
  ) {
    view_data <- compute_sf_view(
      data,
      view = view,
      xlim = view_xlim,
      ylim = view_ylim,
      crs = view_crs,
      margin = margin,
      clip = clip
    )

    if (nrow(view_data) == 0) {
      return(data.frame())
    }

    ggplot2::ggproto_parent(ggplot2::StatSfCoordinates, self)$compute_panel(
      view_data,
      scales,
      coord,
      fun.geometry = fun.geometry
    )
  }
)

#' Select the sf features in a panel that fall within a view
#'
#' Standalone compute function behind [StatSfView] so it can be tested without
#' building a plot. Returns zero rows if no feature falls within the view and
#' the data unchanged if there is no view.
#'
#' @param data A data frame with an sfc geometry column.
#' @param xlim,ylim Limits of the view as numeric vectors of length 2, in `crs`.
#'   Both are required unless `view` is provided.
#' @param crs CRS of `xlim` and `ylim`. If `NULL`, the CRS of the data.
#' @param view Optional `sf`, `sfc`, or `bbox` object that replaces `xlim` and
#'   `ylim`.
#' @noRd
compute_sf_view <- function(
  data,
  view = NULL,
  xlim = NULL,
  ylim = NULL,
  crs = NULL,
  margin = 0.05,
  clip = FALSE
) {
  geom_col <- sf_column_name(data)
  data_sf <- sf::st_as_sf(data, sf_column_name = geom_col)

  view_area <- view_polygon(
    view = view,
    xlim = xlim,
    ylim = ylim,
    crs = crs,
    margin = margin,
    data_crs = sf::st_crs(data_sf)
  )

  if (!is.null(view_area)) {
    if (clip) {
      data_sf <- suppressWarnings(sf::st_intersection(data_sf, view_area))
    } else {
      data_sf <- sf::st_filter(data_sf, view_area, .predicate = sf::st_intersects)
    }
  }

  view_data <- as.data.frame(data_sf)
  view_data[[geom_col]] <- sf::st_geometry(data_sf)
  view_data
}

#' Polygon for a view in the CRS of the data, or `NULL` if there is no view
#' @noRd
view_polygon <- function(
  view = NULL,
  xlim = NULL,
  ylim = NULL,
  crs = NULL,
  margin = 0.05,
  data_crs = NA
) {
  if (!is.null(view)) {
    bbox <- sf::st_bbox(view)
    if (is.na(sf::st_crs(bbox))) {
      sf::st_crs(bbox) <- data_crs
    }
  } else if (!is.null(xlim) && !is.null(ylim)) {
    bbox <- sf::st_bbox(
      c(xmin = min(xlim), ymin = min(ylim), xmax = max(xlim), ymax = max(ylim)),
      crs = crs %||% data_crs
    )
  } else {
    return(NULL)
  }

  dx <- (bbox[["xmax"]] - bbox[["xmin"]]) * margin
  dy <- (bbox[["ymax"]] - bbox[["ymin"]]) * margin
  bbox <- sf::st_bbox(
    c(
      xmin = bbox[["xmin"]] - dx,
      ymin = bbox[["ymin"]] - dy,
      xmax = bbox[["xmax"]] + dx,
      ymax = bbox[["ymax"]] + dy
    ),
    crs = sf::st_crs(bbox)
  )

  area <- densified_bbox_polygon(bbox)

  if (!is.na(data_crs) && !is.na(sf::st_crs(area)) && sf::st_crs(area) != data_crs) {
    area <- sf::st_transform(area, data_crs)
  }

  area
}

#' A bbox as a polygon with extra vertices along each edge, so it is still a
#' good approximation of the box after transforming to another CRS
#' @noRd
densified_bbox_polygon <- function(bbox, n = 20) {
  x <- seq(bbox[["xmin"]], bbox[["xmax"]], length.out = n)
  y <- seq(bbox[["ymin"]], bbox[["ymax"]], length.out = n)

  # Each edge omits its last point (the first point of the next edge) so there
  # are no duplicate vertices, which s2 rejects for lon/lat data
  ring <- rbind(
    cbind(x[-n], bbox[["ymin"]]),
    cbind(bbox[["xmax"]], y[-n]),
    cbind(rev(x)[-n], bbox[["ymax"]]),
    cbind(bbox[["xmin"]], rev(y)[-n])
  )
  ring <- rbind(ring, ring[1, , drop = FALSE])

  sf::st_sfc(sf::st_polygon(list(ring)), crs = sf::st_crs(bbox))
}

#' @noRd
check_view <- function(view, call = rlang::caller_env()) {
  if (is.null(view) || inherits(view, c("sf", "sfc", "bbox"))) {
    return(invisible(view))
  }

  cli::cli_abort(
    c(
      "{.arg view} must be a {.cls sf}, {.cls sfc}, or {.cls bbox} object or {.code NULL}.",
      "x" = "Not {.obj_type_friendly {view}}."
    ),
    call = call
  )
}

#' @noRd
check_view_margin <- function(margin, call = rlang::caller_env()) {
  if (is.numeric(margin) && length(margin) == 1 && !is.na(margin) && margin >= 0) {
    return(invisible(margin))
  }

  cli::cli_abort(
    "{.arg margin} must be a single number greater than or equal to 0.",
    call = call
  )
}
