nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))

test_that("StatSfLocation subsets features by location", {
  built <- ggplot2::ggplot_build(
    ggplot2::ggplot(nc) +
      geom_sf_location(location = nc[1, ], crop = FALSE)
  )
  expect_lt(nrow(built$data[[1]]), nrow(nc))
  expect_gte(nrow(built$data[[1]]), 1)
})

test_that("StatSfLocation returns all features without a location", {
  built <- ggplot2::ggplot_build(
    ggplot2::ggplot(nc) + geom_sf_location()
  )
  expect_equal(nrow(built$data[[1]]), nrow(nc))
})

test_that("stat_sf_location() accepts a geom", {
  layer <- stat_sf_location(geom = "sf", location = nc[1, ])[[1]]
  expect_true(inherits(layer$stat, "StatSfLocation"))
})

test_that("compute_sf_location() subsets features and keeps data columns", {
  data <- as.data.frame(nc[, c("NAME", "AREA")])
  data$PANEL <- factor(1)
  data$geometry <- data$geometry # sfc column

  out <- compute_sf_location(data, location = nc[1, ], crop = FALSE)

  expect_lt(nrow(out), nrow(data))
  expect_true("Ashe" %in% out$NAME)
  expect_s3_class(out$geometry, "sfc")
})

test_that("compute_sf_location() returns data unchanged without a location", {
  data <- as.data.frame(nc[, "NAME"])
  expect_identical(compute_sf_location(data, location = NULL), data)
})

test_that("StatSfLocation returns an empty layer when no feature is in the location", {
  far <- sf::st_sfc(sf::st_point(c(-120, 45)), crs = sf::st_crs(nc))

  expect_no_warning(
    built <- ggplot2::ggplot_build(
      ggplot2::ggplot(nc) + geom_sf_location(location = far, crop = FALSE)
    )
  )
  expect_equal(nrow(built$data[[1]]), 0)
})

test_that("StatSfLocation rejects unsupported location types before building", {
  expect_error(
    ggplot2::ggplot_build(ggplot2::ggplot(nc) + geom_sf_location(location = 1)),
    "location"
  )
})

test_that("geom_sf_location() and stat_sf_location() use ggproto objects", {
  expect_identical(formals(geom_sf_location)$stat, quote(StatSfLocation))
  expect_identical(formals(stat_sf_location)$geom, quote(ggplot2::GeomSf))
})
