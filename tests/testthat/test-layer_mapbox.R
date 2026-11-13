test_that("layer_mapbox errors informatively when no access token is available", {
  skip_if_not_installed("mapboxapi")
  nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
  nc <- sf::st_transform(nc, crs = 3857)

  withr::with_envvar(
    c(MAPBOX_PUBLIC_TOKEN = NA, MAPBOX_SECRET_TOKEN = NA),
    expect_error(
      layer_mapbox(data = nc[1, ]),
      "access token"
    )
  )
})

test_that("make_mapbox_map errors informatively when no access token is available", {
  skip_if_not_installed("mapboxapi")
  nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
  nc <- sf::st_transform(nc, crs = 3857)

  withr::with_envvar(
    c(MAPBOX_PUBLIC_TOKEN = NA, MAPBOX_SECRET_TOKEN = NA),
    expect_error(
      make_mapbox_map(data = nc[1, ]),
      "access token"
    )
  )
})

test_that("make_mapbox_map() deprecates neatline styling arguments", {
  skip_if_not_installed("mapboxapi")
  withr::local_options(lifecycle_verbosity = "warning")
  nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
  nc <- sf::st_transform(nc, crs = 3857)

  withr::with_envvar(
    c(MAPBOX_PUBLIC_TOKEN = NA, MAPBOX_SECRET_TOKEN = NA),
    expect_warning(
      try(make_mapbox_map(data = nc[1, ], linewidth = 1), silent = TRUE),
      class = "lifecycle_warning_deprecated"
    )
  )
})

test_that("the mapbox layer and the neatline get the same bbox", {
  nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
  nc <- sf::st_transform(nc, crs = 3857)[1, ]
  args <- list(x = nc, dist = 10000, unit = "meter", asp = 1.5, crs = 3857)

  from_layer <- rlang::exec(sfext::st_bbox_ext, !!!args)
  from_neatline <- rlang::exec(
    sfext::st_bbox_ext,
    !!!args
  )
  expect_equal(from_layer, from_neatline)

  limits <- layer_neatline(data = nc, dist = 10000, unit = "meter", asp = 1.5, crs = 3857)
  coord <- limits[[which(vapply(limits, inherits, TRUE, "CoordSf"))]]
  expect_equal(unname(coord$limits$x), unname(from_layer[c("xmin", "xmax")]), tolerance = 1e-6)
  expect_equal(unname(coord$limits$y), unname(from_layer[c("ymin", "ymax")]), tolerance = 1e-6)
})
