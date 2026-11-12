nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))

test_that("geom_sf_mask() returns a layer and a default coord", {
  mask <- geom_sf_mask()
  expect_length(mask, 2)
  expect_s3_class(mask[[1]], "LayerInstance")
  expect_true(inherits(mask[[1]]$geom, "GeomSfMask"))
  expect_true(inherits(mask[[1]]$stat, "StatSfMask"))
})

test_that("StatSfMask erases data from the mask area", {
  old_s2 <- suppressMessages(sf::sf_use_s2(FALSE))
  withr::defer(suppressMessages(sf::sf_use_s2(old_s2)))

  p <- ggplot2::ggplot() +
    geom_sf_mask(data = nc[1, ], mask = nc)
  built <- ggplot2::ggplot_build(p)
  mask_geom <- built$data[[1]]$geometry

  expect_s3_class(mask_geom, "sfc")

  # The mask covers the rest of the mask area but not the erased data
  inside_data <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(nc[1, ])))
  inside_rest <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(nc[2:100, ])))
  expect_false(any(lengths(sf::st_intersects(inside_data, mask_geom)) > 0))
  expect_true(all(lengths(sf::st_intersects(inside_rest, mask_geom)) > 0))
  expect_true(all(built$data[[1]]$alpha == 0.5))
})

test_that("geom_sf_mask() uses inherited plot data", {
  built <- ggplot2::ggplot_build(
    ggplot2::ggplot(nc[1:3, ]) + geom_sf_mask(dist = 10000)
  )
  expect_gte(length(built$data[[1]]$geometry), 1)
})

test_that("layer_mask() delegates to geom_sf_mask()", {
  layer <- layer_mask(data = nc[1, ], mask = nc, fill = "black")
  expect_true(inherits(layer$geom, "GeomSfMask"))
  expect_s3_class(
    ggplot2::ggplot_build(ggplot2::ggplot() + layer),
    "ggplot_built"
  )
})

test_that("StatSfMask keeps the CRS of the layer data when crs is set", {
  built <- ggplot2::ggplot_build(
    ggplot2::ggplot() + geom_sf_mask(data = nc[1:3, ], dist = 10000, crs = 3857)
  )
  expect_equal(
    sf::st_crs(built$data[[1]]$geometry),
    sf::st_crs(nc)
  )
})

test_that("compute_sf_mask() returns one row per mask feature in the data CRS", {
  data <- data.frame(PANEL = factor(1), group = -1L, fill = "red")
  data$geometry <- sf::st_geometry(nc[1, ])

  out <- compute_sf_mask(data, mask = nc)

  expect_s3_class(out$geometry, "sfc")
  expect_equal(sf::st_crs(out$geometry), sf::st_crs(nc))
  expect_equal(nrow(out), 100)
  expect_true(all(out$fill == "red"))
})

test_that("compute_sf_mask() returns zero rows when there is nothing to draw", {
  data <- data.frame(PANEL = factor(1), group = -1L)
  data$geometry <- sf::st_geometry(nc[1, ])

  # A mask that is entirely covered by the data
  out <- compute_sf_mask(
    data,
    mask = suppressWarnings(sf::st_buffer(sf::st_geometry(nc[1, ]), -0.01))
  )
  expect_equal(nrow(out), 0)
})

test_that("geom_sf_mask() ignores groups and masks the whole panel", {
  built <- ggplot2::ggplot_build(
    ggplot2::ggplot(nc[1:3, ]) +
      geom_sf_mask(ggplot2::aes(group = NAME), dist = 10000)
  )
  expect_gte(length(built$data[[1]]$geometry), 1)
  expect_equal(length(unique(built$data[[1]]$PANEL)), 1)
})

test_that("geom_sf_mask() and stat_sf_mask() use ggproto objects", {
  expect_identical(formals(geom_sf_mask)$stat, quote(StatSfMask))
  expect_identical(formals(stat_sf_mask)$geom, quote(GeomSfMask))
})
