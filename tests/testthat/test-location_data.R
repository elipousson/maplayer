nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
nc_3857 <- sf::st_transform(nc, 3857)

test_that("location_data() returns an sf subset for a location", {
  out <- location_data(nc_3857, location = nc_3857[1, ], dist = 20000, crs = 3857)

  expect_s3_class(out, "sf")
  expect_lt(nrow(out), nrow(nc))
  expect_true(nc$NAME[[1]] %in% out$NAME)
})

test_that("location_data() keeps whole features unless crop = TRUE", {
  loc <- nc_3857[1, ]
  whole <- location_data(nc_3857, location = loc, dist = 1000, crs = 3857)
  cropped <- location_data(nc_3857, location = loc, dist = 1000, crop = TRUE, crs = 3857)

  area <- function(x) sum(as.numeric(sf::st_area(x)))
  expect_lt(area(cropped), area(whole))
})

test_that("location_data() applies fn to the data", {
  out <- location_data(
    nc_3857,
    location = nc_3857[1:10, ],
    fn = \(x) dplyr::mutate(x, flag = TRUE),
    crs = 3857
  )
  expect_true("flag" %in% names(out))
})

test_that("in_location() returns a function that filters the plot data", {
  fn <- in_location(nc_3857[1, ], dist = 20000, crs = 3857)
  expect_type(fn, "closure")

  p <- ggplot2::ggplot(nc_3857) + ggplot2::geom_sf(data = fn)
  rows <- nrow(ggplot2::ggplot_build(p)$data[[1]])
  expect_lt(rows, nrow(nc))
  expect_gte(rows, 1)
})

test_that("in_location() matches location_data() for the same arguments", {
  expect_equal(
    in_location(nc_3857[1, ], dist = 20000, crs = 3857)(nc_3857),
    location_data(nc_3857, location = nc_3857[1, ], dist = 20000, crs = 3857)
  )
})

test_that("in_location() works with a layer from another geom", {
  p <- ggplot2::ggplot(nc_3857) +
    ggplot2::geom_sf_text(
      ggplot2::aes(label = NAME),
      data = in_location(nc_3857[1, ], dist = 5000, crs = 3857)
    )
  expect_lt(nrow(ggplot2::ggplot_build(p)$data[[1]]), nrow(nc))
})

test_that("layer_location_data() with inherited data matches in_location()", {
  p_layer <- ggplot2::ggplot(nc_3857) +
    layer_location_data(location = nc_3857[1, ], dist = 20000, crop = FALSE, crs = 3857)
  p_helper <- ggplot2::ggplot(nc_3857) +
    ggplot2::geom_sf(data = in_location(nc_3857[1, ], dist = 20000, crs = 3857))

  expect_equal(
    nrow(ggplot2::ggplot_build(p_layer)$data[[1]]),
    nrow(ggplot2::ggplot_build(p_helper)$data[[1]])
  )
})

test_that("layer_location_data() deprecates package and filetype", {
  withr::local_options(lifecycle_verbosity = "warning")

  expect_warning(
    layer_location_data(data = nc_3857, package = "sf"),
    class = "lifecycle_warning_deprecated"
  )
  expect_warning(
    layer_location_data(data = nc_3857, filetype = "gpkg"),
    class = "lifecycle_warning_deprecated"
  )
  expect_no_warning(layer_location_data(data = nc_3857, fileext = "gpkg"))
})

test_that("layer_location_data() keeps whole features by default", {
  loc <- nc_3857[1, ]
  whole <- layer_location_data(data = nc_3857, location = loc, dist = 1000, crs = 3857)
  cropped <- layer_location_data(data = nc_3857, location = loc, dist = 1000, crop = TRUE, crs = 3857)

  area <- function(layer) sum(as.numeric(sf::st_area(layer[[1]]$data)))
  expect_gt(area(whole), area(cropped))
})
