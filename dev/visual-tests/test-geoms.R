# Visual baselines for the ggproto-based geoms and stats.

nc <- visual_nc()

test_that("visual: geom_sf_mask", {
  expect_visual(
    "geom-mask-data-mask",
    ggplot2::ggplot() + ggplot2::geom_sf(data = nc) + geom_sf_mask(data = nc[1, ], mask = nc)
  )
  expect_visual(
    "geom-mask-inherited-dist",
    ggplot2::ggplot(nc[1:3, ]) + ggplot2::geom_sf() + geom_sf_mask(dist = 30000)
  )
  expect_visual(
    "geom-mask-facet",
    ggplot2::ggplot(nc[1:6, ]) +
      ggplot2::geom_sf() +
      geom_sf_mask(dist = 10000) +
      ggplot2::facet_wrap(ggplot2::vars(NAME))
  )
})

test_that("visual: geom_sf_location", {
  expect_visual(
    "geom-location-subset",
    ggplot2::ggplot(nc) +
      ggplot2::geom_sf(fill = "gray80") +
      geom_sf_location(location = nc[1:3, ], dist = 30000, fill = "orange")
  )
  expect_visual(
    "geom-location-crop",
    ggplot2::ggplot(nc) +
      geom_sf_location(location = nc[1, ], dist = 30000, crop = TRUE)
  )
  expect_visual(
    "geom-location-mapped-fill",
    ggplot2::ggplot(nc) +
      geom_sf_location(ggplot2::aes(fill = AREA), location = nc[1:3, ], dist = 30000, crop = FALSE)
  )
})

test_that("visual: geom_sf_view", {
  nc_3857 <- sf::st_transform(nc, 3857)
  expect_visual(
    "geom-view-filter",
    ggplot2::ggplot(nc_3857) +
      geom_sf_view(fill = "gray80") +
      layer_neatline(data = nc_3857[c(10, 11), ], dist = 20000)
  )
  expect_visual(
    "geom-view-clip",
    ggplot2::ggplot(nc_3857) +
      geom_sf_view(fill = "gray80", clip = TRUE, margin = 0.05) +
      layer_neatline(data = nc_3857[c(10, 11), ], dist = 20000)
  )
  expect_visual(
    "geom-view-mask-aligned",
    ggplot2::ggplot(nc_3857) +
      geom_sf_view(fill = "gray80") +
      geom_sf_mask(data = nc_3857[10, ], dist = 40000) +
      layer_neatline(data = nc_3857[10, ], dist = 40000)
  )
})
