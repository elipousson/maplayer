test_that("coord_sf_view() carries the view computed from data", {
  nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
  coord <- coord_sf_view(nc[1, ], dist = 10000)

  expect_s3_class(coord, "CoordSfView")
  expect_s3_class(coord, "CoordSf")
  expect_s3_class(coord$view, "maplayer_sf_view")
  expect_true(coord$view$has_limits)
  expect_equal(coord$limits$x, coord$view$xlim)
  expect_equal(sf::st_crs(coord$view$bbox), coord$view$crs)
  expect_equal(unname(coord$view$bbox[c("xmin", "xmax")]), coord$view$xlim)
})

test_that("coord_sf_view() without limits pads and has no view bbox", {
  coord <- coord_sf_view()
  expect_false(coord$view$has_limits)
  expect_null(coord$view$bbox)
  expect_true(coord$expand)
})

test_that("get_coord_view() reads a CoordSfView and a plain coord_sf()", {
  nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
  coord <- coord_sf_view(nc[1, ])
  expect_equal(get_coord_view(coord)$xlim, coord$view$xlim)

  plain <- ggplot2::coord_sf(xlim = c(-81, -80), ylim = c(36, 37), default_crs = 4326)
  view <- get_coord_view(plain)
  expect_equal(view$xlim, c(-81, -80))
  expect_equal(view$crs, 4326)
})

test_that("stats filter to the view of a CoordSfView", {
  nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
  p <- ggplot2::ggplot() +
    geom_sf_view(data = nc) +
    layer_neatline(nc[1, ])
  built <- ggplot2::ggplot_build(p)
  expect_lt(nrow(built@data[[1]]), nrow(nc))
  expect_gte(nrow(built@data[[1]]), 1)
})
