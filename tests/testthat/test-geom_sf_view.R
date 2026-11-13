nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
nc_3857 <- sf::st_transform(nc, 3857)

layer_rows <- function(plot, i = 1) {
  nrow(ggplot2::ggplot_build(plot)$data[[i]])
}

test_that("compute_sf_view() keeps whole features that intersect the view", {
  data <- as.data.frame(nc_3857)
  bbox <- sf::st_bbox(nc_3857[1, ])

  view_data <- compute_sf_view(
    data,
    xlim = c(bbox[["xmin"]], bbox[["xmax"]]),
    ylim = c(bbox[["ymin"]], bbox[["ymax"]]),
    margin = 0
  )

  expect_lt(nrow(view_data), nrow(nc))
  expect_gte(nrow(view_data), 1)
  # features are whole, not cropped
  expect_identical(
    sf::st_geometry(view_data$geometry)[[1]],
    sf::st_geometry(nc_3857)[[which(nc_3857$NAME == view_data$NAME[[1]])]]
  )
})

test_that("compute_sf_view() clips geometry to the view when clip = TRUE", {
  data <- as.data.frame(nc_3857)
  bbox <- sf::st_bbox(nc_3857[1, ])
  lims <- list(
    xlim = c(bbox[["xmin"]], bbox[["xmax"]]),
    ylim = c(bbox[["ymin"]], bbox[["ymax"]])
  )

  clipped <- compute_sf_view(data, xlim = lims$xlim, ylim = lims$ylim, margin = 0, clip = TRUE)
  whole <- compute_sf_view(data, xlim = lims$xlim, ylim = lims$ylim, margin = 0)

  clipped_bbox <- sf::st_bbox(clipped$geometry)
  expect_gte(clipped_bbox[["xmin"]], bbox[["xmin"]] - 1)
  expect_lte(clipped_bbox[["xmax"]], bbox[["xmax"]] + 1)

  whole_bbox <- sf::st_bbox(whole$geometry)
  expect_lt(whole_bbox[["xmin"]], bbox[["xmin"]])
})

test_that("compute_sf_view() margin keeps features just outside the view", {
  data <- as.data.frame(nc_3857)
  bbox <- sf::st_bbox(nc_3857[1, ])
  lims <- list(
    xlim = c(bbox[["xmin"]], bbox[["xmax"]]),
    ylim = c(bbox[["ymin"]], bbox[["ymax"]])
  )

  tight <- compute_sf_view(data, xlim = lims$xlim, ylim = lims$ylim, margin = 0)
  padded <- compute_sf_view(data, xlim = lims$xlim, ylim = lims$ylim, margin = 1)

  expect_gt(nrow(padded), nrow(tight))
})

test_that("compute_sf_view() reprojects limits given in another CRS", {
  data <- as.data.frame(nc_3857)
  bbox <- sf::st_bbox(nc[1, ]) # NAD27 lon/lat

  view_data <- compute_sf_view(
    data,
    xlim = c(bbox[["xmin"]], bbox[["xmax"]]),
    ylim = c(bbox[["ymin"]], bbox[["ymax"]]),
    crs = sf::st_crs(nc),
    margin = 0
  )

  expect_lt(nrow(view_data), nrow(nc))
  expect_true(nc_3857$NAME[[1]] %in% view_data$NAME)
})

test_that("compute_sf_view() returns data unchanged with no view", {
  data <- as.data.frame(nc_3857)

  expect_equal(nrow(compute_sf_view(data)), nrow(nc))
  expect_equal(nrow(compute_sf_view(data, xlim = c(0, 1))), nrow(nc))
})

test_that("compute_sf_view() returns zero rows when nothing is in view", {
  data <- as.data.frame(nc_3857)
  view_data <- compute_sf_view(data, xlim = c(0, 1), ylim = c(0, 1), margin = 0)
  expect_equal(nrow(view_data), 0)
  expect_true("geometry" %in% names(view_data))
})

test_that("compute_sf_view() accepts an explicit view", {
  data <- as.data.frame(nc_3857)
  view_data <- compute_sf_view(data, view = nc_3857[1, ], margin = 0)
  expect_lt(nrow(view_data), nrow(nc))
  expect_true(nc_3857$NAME[[1]] %in% view_data$NAME)
})

test_that("geom_sf_view() filters to the coord limits at build time", {
  p <- ggplot2::ggplot(nc_3857) +
    geom_sf_view() +
    layer_neatline(data = nc_3857[1, ], dist = 5000)

  expect_lt(layer_rows(p), nrow(nc))
  expect_gte(layer_rows(p), 1)
})

test_that("geom_sf_view() draws everything when the plot has no limits", {
  p <- ggplot2::ggplot(nc_3857) + geom_sf_view()
  expect_equal(layer_rows(p), nrow(nc))
})

test_that("geom_sf_view() works when the limits CRS differs from the data CRS", {
  # neatline limits in NAD27 from data in NAD27; layer data in 3857
  p <- ggplot2::ggplot() +
    geom_sf_view(data = nc_3857) +
    layer_neatline(data = nc[1, ], dist = 5000)

  rows <- layer_rows(p)
  expect_lt(rows, nrow(nc))
  expect_gte(rows, 1)
})

test_that("geom_sf_view() agrees with the mask layer and the panel", {
  p <- ggplot2::ggplot() +
    geom_sf_view(data = nc_3857) +
    layer_neatline(data = nc_3857[10, ], dist = 20000)

  b <- ggplot2::ggplot_build(p)
  pp <- b$layout$panel_params[[1]]
  # all drawn features intersect the panel
  box <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = pp$x_range[1], xmax = pp$x_range[2], ymin = pp$y_range[1], ymax = pp$y_range[2]),
    crs = 3857
  ))
  expect_true(all(lengths(sf::st_intersects(sf::st_as_sf(b$data[[1]]), box)) > 0))
})

test_that("geom_sf_view() filters each facet panel to the view", {
  p <- ggplot2::ggplot(nc_3857) +
    geom_sf_view() +
    ggplot2::facet_wrap(~ SID74 > 10) +
    layer_neatline(data = nc_3857[1:30, ], dist = 5000)

  b <- ggplot2::ggplot_build(p)
  d <- b$data[[1]]
  expect_lt(nrow(d), nrow(nc))
  expect_setequal(as.character(unique(d$PANEL)), c("1", "2"))
})

test_that("geom_sf_view() works with a data function for transforms", {
  p <- ggplot2::ggplot(nc_3857) +
    geom_sf_view(data = \(x) dplyr::filter(x, AREA > 0.2)) +
    layer_neatline(data = nc_3857[1:30, ], dist = 5000)
  expect_lt(layer_rows(p), sum(nc$AREA > 0.2) + 1)
})

test_that("geom_sf_view() view argument sets the view for one layer", {
  p <- ggplot2::ggplot(nc_3857) + geom_sf_view(view = nc_3857[1, ], margin = 0)
  expect_lt(layer_rows(p), nrow(nc))
})

test_that("geom_sf_view() validates view and margin", {
  expect_error(
    ggplot2::ggplot_build(ggplot2::ggplot(nc_3857) + geom_sf_view(view = 1)),
    "view"
  )
  expect_error(
    ggplot2::ggplot_build(ggplot2::ggplot(nc_3857) + geom_sf_view(margin = -1)),
    "margin"
  )
})

test_that("geom_sf_view() drops the layer cleanly when nothing is in view", {
  p <- ggplot2::ggplot(nc_3857) +
    geom_sf_view(view = sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 1, ymax = 1), crs = 3857), margin = 0)
  expect_no_warning(b <- ggplot2::ggplot_build(p))
  expect_equal(nrow(b$data[[1]]), 0)
})

test_that("stat_sf_view() uses the geom provided", {
  p <- ggplot2::ggplot(nc_3857) +
    stat_sf_view(geom = "sf", view = nc_3857[1, ], margin = 0)
  expect_s3_class(ggplot2::ggplot_build(p)$data[[1]], "data.frame")
})

test_that("geom_sf_view() defaults to the exported ggproto objects", {
  layer <- geom_sf_view()[[1]]
  expect_identical(layer$stat, StatSfView)
})

test_that("geom_sf_view() makes the saved vector file much smaller", {
  skip_if_not_installed("svglite")

  svg_size <- function(plot) {
    path <- withr::local_tempfile(fileext = ".svg")
    suppressMessages(ggplot2::ggsave(path, plot, width = 5, height = 4, device = svglite::svglite))
    file.size(path)
  }

  view <- nc_3857[c(10, 11), ]

  unfiltered <- svg_size(
    ggplot2::ggplot(nc_3857) +
      ggplot2::geom_sf() +
      layer_neatline(data = view, dist = 20000)
  )
  filtered <- svg_size(
    ggplot2::ggplot(nc_3857) +
      geom_sf_view() +
      layer_neatline(data = view, dist = 20000)
  )

  # the plot looks the same; only the features in view are written to the file
  expect_lt(filtered, unfiltered / 4)
})

test_that("StatSfViewCoordinates only labels features in view", {
  nc <- sf::st_transform(sf::read_sf(system.file("shape/nc.shp", package = "sf")), 3857)

  n_labels <- function(plot, i = 2) nrow(ggplot2::ggplot_build(plot)$data[[i]])

  base <- ggplot2::ggplot(nc) + ggplot2::geom_sf()
  with_view <- base +
    ggplot2::geom_sf_text(ggplot2::aes(label = NAME), stat = StatSfViewCoordinates) +
    layer_neatline(data = nc[1, ], dist = 20000)
  without_view <- base +
    ggplot2::geom_sf_text(ggplot2::aes(label = NAME), stat = StatSfViewCoordinates)

  expect_lt(n_labels(with_view), nrow(nc))
  expect_gt(n_labels(with_view), 0)
  expect_equal(n_labels(without_view), nrow(nc))
})

test_that("layer_labelled() only labels features in view", {
  nc <- sf::st_transform(sf::read_sf(system.file("shape/nc.shp", package = "sf")), 3857)

  plot <- ggplot2::ggplot(nc) +
    ggplot2::geom_sf() +
    layer_labelled(data = nc, label_col = "NAME") +
    layer_neatline(data = nc[1, ], dist = 20000)

  expect_lt(nrow(ggplot2::ggplot_build(plot)$data[[2]]), nrow(nc))
})
