test_that("layer_neatline works", {
  nc <- sf::st_read(system.file("shape/nc.shp", package = "sf"))
  nc_map <-
    ggplot2::ggplot(nc) +
    ggplot2::geom_sf()
  # Check class with default params
  expect_s3_class(
    nc_map +
      layer_neatline(data = nc[1, ]),
    "ggplot"
  )
  # Check class with expand parameter TRUE
  expect_s3_class(
    nc_map +
      layer_neatline(data = nc[1, ], expand = TRUE),
    "ggplot"
  )
  # vdiffr::expect_doppelganger(
  #   title = "layer_neatline",
  #   fig = nc_map +
  #     layer_neatline(data = nc[1, ])
  # )
  expect_s3_class(
    nc_map +
      layer_neatline(data = nc[1, ], bgcolor = "none", color = "none"),
    "gg"
  )
  # vdiffr::expect_doppelganger(
  #   title = "layer_neatline-bgcolor-none-color-none",
  #   fig = nc_map +
  #     layer_neatline(data = nc[1, ], bgcolor = "none", color = "none")
  # )
  expect_s3_class(
    nc_map +
      layer_neatline(data = nc[1, ], bgcolor = NA, color = NA),
    "gg"
  )
  # vdiffr::expect_doppelganger(
  #   title = "layer_neatline-bgcolor-na-color-na",
  #   fig = nc_map +
  #     layer_neatline(data = nc[1, ], bgcolor = NA, color = NA)
  # )
  expect_s3_class(
    nc_map +
      layer_neatline(data = nc[1, ], hide_grid = FALSE),
    "gg"
  )
  # vdiffr::expect_doppelganger(
  #   title = "layer_neatline-hide-grid-false",
  #   fig = nc_map +
  #     layer_neatline(data = nc[1, ], hide_grid = FALSE)
  # )
  expect_s3_class(
    nc_map +
      layer_neatline(data = nc[1, ], label_axes = "--EN"),
    "gg"
  )
  # vdiffr::expect_doppelganger(
  #   title = "layer_neatline-label-axes--EN",
  #   fig = nc_map +
  #     layer_neatline(data = nc[1, ], label_axes = "--EN")
  # )
})

test_that("set_neatline works", {
  nc <- sf::st_read(system.file("shape/nc.shp", package = "sf"))
  nc_map <- ggplot2::ggplot(nc) +
    ggplot2::geom_sf()
  # Check class with default params
  expect_s3_class(set_neatline(nc_map, data = nc[1, ]), "ggplot")

  expect_s3_class(
    set_neatline(nc_map, data = nc[1, ], neatline = FALSE),
    "ggplot"
  )

  expect_s3_class(
    set_neatline(nc_map, neatline = layer_neatline(data = nc[1, ])),
    "ggplot"
  )

  # vdiffr::expect_doppelganger(
  #   title = "set_neatline",
  #   fig = set_neatline(nc_map, data = nc[1, ])
  # )
  # vdiffr::expect_doppelganger(
  #   title = "set_neatline-neatline-false",
  #   fig = set_neatline(nc_map, data = nc[1, ], neatline = FALSE)
  # )
  # vdiffr::expect_doppelganger(
  #   title = "set_neatline-neatline-layer",
  #   fig = set_neatline(nc_map, neatline = layer_neatline(data = nc[1, ]))
  # )
})

test_that("layer_neatline limits are correct when data CRS differs from the plot CRS", {
  nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
  nc_3857 <- sf::st_transform(nc, 3857)
  target <- nc[1, ]

  # Fraction of the panel filled by the target; NULL if it is not contained
  fill_ratio <- function(plot) {
    pp <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]
    bb <- sf::st_bbox(sf::st_transform(target, sf::st_crs(pp$crs)))
    xr <- pp$x_range
    yr <- pp$y_range
    # The panel is exactly the limits (no padding), so allow for reprojection
    # rounding at the edges
    tol <- 0.005 * c(diff(xr), diff(yr))
    contained <- bb[["xmin"]] >= xr[1] - tol[1] && bb[["xmax"]] <= xr[2] + tol[1] &&
      bb[["ymin"]] >= yr[1] - tol[2] && bb[["ymax"]] <= yr[2] + tol[2]
    if (!contained) {
      return(NULL)
    }
    (bb[["xmax"]] - bb[["xmin"]]) * (bb[["ymax"]] - bb[["ymin"]]) /
      (diff(xr) * diff(yr))
  }

  # NAD27 data, plot CRS set to 3857 by the first layer
  expect_gt(
    fill_ratio(
      ggplot2::ggplot() + ggplot2::geom_sf(data = nc_3857) +
        layer_neatline(data = target)
    ),
    0.5
  )
  # 3857 data, plot CRS set to NAD27 by the first layer
  expect_gt(
    fill_ratio(
      ggplot2::ggplot() + ggplot2::geom_sf(data = nc) +
        layer_neatline(data = nc_3857[1, ])
    ),
    0.5
  )
  # With a distance buffer
  expect_gt(
    fill_ratio(
      ggplot2::ggplot() + ggplot2::geom_sf(data = nc_3857) +
        layer_neatline(data = target, dist = 20000)
    ),
    0.2
  )
})

test_that("layer_neatline() only pads the panel when there are no limits", {
  nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
  nc <- sf::st_transform(nc, 3857)

  coord_of <- function(x) x[[which(vapply(x, inherits, TRUE, "CoordSf"))]]

  expect_false(coord_of(layer_neatline(data = nc[1, ], dist = 5000))$expand)
  expect_false(coord_of(layer_neatline(xlim = c(0, 1), ylim = c(0, 1)))$expand)
  expect_true(coord_of(layer_neatline())$expand)
  expect_true(coord_of(layer_neatline(data = nc[1, ], expand = TRUE))$expand)
})

test_that("layer_mask(neatline = TRUE) panel matches the mask area", {
  nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
  p <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = nc) +
    layer_mask(data = nc[10, ], dist = 100000, neatline = TRUE)
  b <- ggplot2::ggplot_build(p)
  lims <- b$layout$coord$limits
  pp <- b$layout$panel_params[[1]]
  expect_equal(unname(pp$x_range), unname(lims$x), tolerance = 1e-6)
  expect_equal(unname(pp$y_range), unname(lims$y), tolerance = 1e-6)
})
