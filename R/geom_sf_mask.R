#' Mask the area around (or outside) sf features
#'
#' `geom_sf_mask()` and `stat_sf_mask()` draw a mask over the area surrounding
#' the features in a layer. The mask is the bounding box of the layer data
#' (optionally adjusted with `dist`, `diag_ratio`, and `asp`) with the data
#' erased, or a custom `mask` area with the data erased. Because the mask is
#' computed by the stat, it is derived from the data that reaches the layer
#' (including data inherited from [ggplot2::ggplot()]) at render time.
#'
#' @section Aesthetics:
#' `geom_sf_mask()` understands the aesthetics of [ggplot2::geom_sf()] and
#' requires `geometry`, which is mapped automatically for `sf` data. The
#' default `fill`, `colour`, and `alpha` differ from [ggplot2::geom_sf()]: the
#' mask is a translucent white polygon with no outline.
#'
#' @inheritParams ggplot2::geom_sf
#' @param mask A `sf`, `sfc`, or `bbox` object defining the mask area.
#'   `dist`, `diag_ratio`, and `asp` are ignored if a `mask` is provided.
#' @inheritParams sfext::st_bbox_ext
#' @param ... Other arguments passed on to [ggplot2::layer_sf()] as aesthetics
#'   or parameters.
#' @return A list with a ggplot2 layer and a [ggplot2::coord_sf()] default, as
#'   returned by [ggplot2::geom_sf()].
#' @seealso [layer_mask()] for the higher-level helper that can also set a
#'   neatline.
#' @family geom
#' @export
#' @examples
#' nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
#'
#' ggplot2::ggplot(nc) +
#'   ggplot2::geom_sf() +
#'   geom_sf_mask(data = nc[1, ], mask = nc)
geom_sf_mask <- function(
  mapping = ggplot2::aes(),
  data = NULL,
  stat = StatSfMask,
  position = "identity",
  ...,
  mask = NULL,
  dist = NULL,
  diag_ratio = NULL,
  unit = NULL,
  asp = NULL,
  crs = NULL,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  new_sf_layer(
    geom = GeomSfMask,
    stat = stat,
    mapping = mapping,
    data = data,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = rlang::list2(
      mask = mask,
      dist = dist,
      diag_ratio = diag_ratio,
      unit = unit,
      asp = asp,
      crs = crs,
      na.rm = na.rm,
      ...
    )
  )
}

#' @rdname geom_sf_mask
#' @export
stat_sf_mask <- function(
  mapping = ggplot2::aes(),
  data = NULL,
  geom = GeomSfMask,
  position = "identity",
  ...,
  mask = NULL,
  dist = NULL,
  diag_ratio = NULL,
  unit = NULL,
  asp = NULL,
  crs = NULL,
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE
) {
  new_sf_layer(
    geom = geom,
    stat = StatSfMask,
    mapping = mapping,
    data = data,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = rlang::list2(
      mask = mask,
      dist = dist,
      diag_ratio = diag_ratio,
      unit = unit,
      asp = asp,
      crs = crs,
      na.rm = na.rm,
      ...
    )
  )
}

#' ggproto classes for sf masks
#'
#' @rdname maplayer-ggproto
#' @format NULL
#' @usage NULL
#' @export
StatSfMask <- ggplot2::ggproto(
  "StatSfMask",
  ggplot2::StatSf,
  compute_panel = function(
    self,
    data,
    scales,
    coord,
    mask = NULL,
    dist = NULL,
    diag_ratio = NULL,
    unit = NULL,
    asp = NULL,
    crs = NULL
  ) {
    mask_data <- compute_sf_mask(
      data,
      mask = mask,
      dist = dist,
      diag_ratio = diag_ratio,
      unit = unit,
      asp = asp,
      crs = crs
    )

    # Nothing to draw (e.g. the data covers the whole mask area)
    if (nrow(mask_data) == 0) {
      return(mask_data)
    }

    ggplot2::ggproto_parent(ggplot2::StatSf, self)$compute_panel(
      mask_data,
      scales,
      coord
    )
  }
)

#' @rdname maplayer-ggproto
#' @format NULL
#' @usage NULL
#' @export
GeomSfMask <- ggplot2::ggproto(
  "GeomSfMask",
  ggplot2::GeomSf,
  default_aes = ggplot2::aes(
    shape = NULL,
    colour = NA,
    fill = "white",
    size = NULL,
    linewidth = NULL,
    linetype = ggplot2::from_theme(linetype),
    alpha = 0.5,
    stroke = 0.5
  )
)

#' Compute the mask for the sf features in a panel
#'
#' Standalone compute function behind [StatSfMask] so it can be tested without
#' building a plot. Returns one row per mask feature (the first row's
#' aesthetics are repeated), in the CRS of the input geometry, or zero rows if
#' there is nothing left to draw.
#'
#' @param data A data frame with an sfc geometry column.
#' @noRd
compute_sf_mask <- function(
  data,
  mask = NULL,
  dist = NULL,
  diag_ratio = NULL,
  unit = NULL,
  asp = NULL,
  crs = NULL
) {
  geom_col <- sf_column_name(data)
  features <- sf::st_sf(geometry = data[[geom_col]])

  mask_sf <- make_mask_data(
    features,
    dist = dist,
    diag_ratio = diag_ratio,
    unit = unit,
    asp = asp,
    crs = crs,
    mask = mask
  )

  # `crs` only sets the CRS used to adjust the mask area (e.g. a distance
  # buffer in meters); the geometry keeps the CRS of the layer data.
  mask_geometry <- sf::st_transform(
    sf::st_geometry(mask_sf),
    sf::st_crs(data[[geom_col]])
  )
  mask_geometry <- mask_geometry[!sf::st_is_empty(mask_geometry)]

  if (length(mask_geometry) == 0) {
    return(data[0, , drop = FALSE])
  }

  # st_erase() returns one feature per mask feature. They are kept as is (a
  # spherical st_union() fails on some valid planar data) and take the first
  # row's (constant) aesthetics.
  mask_data <- data[rep(1L, length(mask_geometry)), , drop = FALSE]
  mask_data[[geom_col]] <- mask_geometry
  mask_data
}
