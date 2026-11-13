# Visual baselines for existing layer_* functions.

nc <- visual_nc()
nc_3857 <- visual_nc(3857)
nc_map <- ggplot2::ggplot(nc) + ggplot2::geom_sf()

test_that("visual: layer_neatline", {
  expect_visual("neatline-default", nc_map + layer_neatline(data = nc[1, ]))
  expect_visual(
    "neatline-asp-style",
    ggplot2::ggplot() +
      layer_location_data(data = nc) +
      layer_neatline(data = nc[1, ], asp = 1, color = "red", linewidth = 1, linetype = "dashed")
  )
  expect_visual(
    "neatline-dist-mi",
    ggplot2::ggplot() +
      layer_location_data(data = nc) +
      layer_neatline(data = nc[1, ], dist = 20, unit = "mi", color = "none")
  )
  expect_visual(
    "neatline-none",
    nc_map + layer_neatline(data = nc[1, ], bgcolor = "none", color = "none")
  )
  expect_visual(
    "neatline-na",
    nc_map + layer_neatline(data = nc[1, ], bgcolor = NA, color = NA)
  )
  expect_visual(
    "neatline-grid",
    nc_map + layer_neatline(data = nc[1, ], hide_grid = FALSE)
  )
  expect_visual(
    "neatline-axes-en",
    nc_map + layer_neatline(data = nc[1, ], label_axes = "--EN")
  )
  expect_visual(
    "set-neatline",
    set_neatline(nc_map, data = nc[1, ])
  )
})

test_that("visual: layer_mask", {
  expect_visual(
    "mask-data-mask",
    ggplot2::ggplot() + ggplot2::geom_sf(data = nc) + layer_mask(data = nc[1, ], mask = nc)
  )
  expect_visual(
    "mask-neatline",
    ggplot2::ggplot() + ggplot2::geom_sf(data = nc) + layer_mask(data = nc[10, ], neatline = TRUE)
  )
  expect_visual(
    "mask-dist-neatline",
    ggplot2::ggplot() +
      ggplot2::geom_sf(data = nc) +
      layer_mask(data = nc[10, ], dist = 100000, neatline = TRUE)
  )
  expect_visual(
    "mask-custom-style",
    ggplot2::ggplot() +
      ggplot2::geom_sf(data = nc) +
      layer_mask(data = nc[1:3, ], mask = nc, fill = "navy", alpha = 0.7, color = "red")
  )
})

test_that("visual: layer_frame", {
  frame_map <- function(...) {
    ggplot2::ggplot(nc) + layer_frame(...) + ggplot2::geom_sf()
  }
  expect_visual("frame-default", frame_map(data = nc))
  expect_visual("frame-square", frame_map(data = nc, style = "square"))
  # Known issue (see dev/visual notes): frame_map(style = "square") with
  # inherited data errors in layer_data().
  expect_visual("frame-rect", frame_map(data = nc, style = "rect"))
  expect_visual("frame-buffer", frame_map(data = nc, style = "buffer", dist = 50, unit = "mi"))
  expect_visual("frame-none", frame_map(data = nc, style = "none"))

  raleigh_msa <- getdata::get_location(
    type = nc,
    name_col = "NAME",
    name = c("Franklin", "Johnston", "Wake"),
    crs = 3857
  )
  expect_visual(
    "frame-circle-example",
    ggplot2::ggplot() +
      layer_frame(data = raleigh_msa, style = "circle", fill = "lightyellow", inscribed = FALSE) +
      layer_location_data(data = raleigh_msa, mapping = ggplot2::aes(fill = NAME), alpha = 0.5) +
      ggplot2::guides(fill = "none")
  )
})

test_that("visual: layer_location and layer_location_context", {
  expect_visual(
    "location-type",
    ggplot2::ggplot(nc) +
      ggplot2::geom_sf(fill = NA) +
      layer_location(
        type = nc, name = "1825", name_col = "CNTY_",
        linewidth = 0.5, linetype = "solid", fill = "red"
      )
  )
  expect_visual(
    "location-mask-label",
    ggplot2::ggplot(nc) +
      ggplot2::geom_sf(fill = NA) +
      layer_location(
        data = nc[1:3, ], fill = "yellow", alpha = 0.5,
        label_geom = "text", label_col = "NAME", mask = TRUE
      )
  )
  expect_visual(
    "location-context",
    ggplot2::ggplot() +
      layer_location_context(context = nc_3857, location = nc_3857[1, ])
  )
})

test_that("visual: layer_location_data", {
  path <- system.file("shape/nc.shp", package = "sf")
  data <- getdata::get_location(type = path, crs = 3857)
  location <- getdata::get_location(
    type = nc, name = "Ashe", name_col = "NAME", crs = 3857
  )

  expect_visual(
    "location-data-path-fill",
    ggplot2::ggplot() +
      layer_location_data(data = path, crs = 3857, ggplot2::aes(fill = AREA))
  )
  expect_visual(
    "location-data-geom-sf-label",
    ggplot2::ggplot() +
      layer_location_data(
        data = data, location = location, geom = "sf", crop = FALSE, color = "red"
      ) +
      layer_location_data(
        data = data, location = location, geom = "label",
        label_col = "NAME", crop = FALSE, color = "red"
      )
  )
  expect_visual(
    "location-data-location-dist",
    ggplot2::ggplot() +
      layer_location_data(data = data, location = location, dist = 30000, crop = FALSE)
  )
  expect_visual(
    "location-data-crop",
    ggplot2::ggplot() +
      layer_location_data(data = data, location = location, dist = 30000, crop = TRUE)
  )
  expect_visual(
    "location-data-layer-fn",
    ggplot2::ggplot() +
      layer_location_data(
        data = data, location = location, layer_fn = ggplot2::geom_sf,
        crop = FALSE, color = "red"
      )
  )
  expect_visual(
    "location-data-layer-fn-lambda",
    ggplot2::ggplot() +
      layer_location_data(
        data = data, location = location,
        layer_fn = ~ ggplot2::geom_sf_text(
          data = .x, ggplot2::aes(label = NAME), size = 8, color = "red"
        ),
        crop = FALSE
      )
  )
  expect_visual(
    "location-data-text",
    ggplot2::ggplot() +
      layer_location_data(data = nc_3857, geom = "text", label_col = "NAME", size = 2)
  )
})

test_that("visual: labels and repel", {
  expect_visual(
    "labelled-name",
    ggplot2::ggplot(nc_3857) +
      ggplot2::geom_sf() +
      layer_labelled(data = nc_3857, label_col = "NAME", size = 2)
  )
  expect_visual(
    "labelled-label-geom",
    ggplot2::ggplot(nc_3857) +
      ggplot2::geom_sf() +
      layer_labelled(data = nc_3857[1:10, ], label_col = "NAME", geom = "label", size = 2)
  )
  expect_visual(
    "labelled-in-view",
    ggplot2::ggplot(nc_3857) +
      ggplot2::geom_sf() +
      layer_labelled(data = nc_3857, label_col = "NAME", size = 2) +
      layer_neatline(data = nc_3857[1, ], dist = 30000)
  )
  skip_if_not_installed("ggrepel")
  withr::local_seed(1)
  expect_visual(
    "repel-text",
    ggplot2::ggplot(nc_3857) +
      ggplot2::geom_sf() +
      layer_repel(data = nc_3857[1:15, ], label_col = "NAME", geom = "text", size = 2, seed = 1)
  )
  expect_visual(
    "repel-label",
    ggplot2::ggplot(nc_3857) +
      ggplot2::geom_sf() +
      layer_repel(data = nc_3857[1:15, ], label_col = "NAME", geom = "label", size = 2, seed = 1)
  )
})

test_that("visual: layer_count", {
  skip_if_not_installed("lwgeom")
  withr::local_seed(2)
  points <- sf::st_sample(nc, 75)
  expect_visual(
    "count-location",
    ggplot2::ggplot() + layer_count(data = points, location = nc)
  )
  expect_visual(
    "count-id",
    ggplot2::ggplot() + layer_count(data = points, y = nc, .id = "FIPS")
  )
  expect_visual(
    "count-show-data-label",
    ggplot2::ggplot() +
      layer_count(
        data = sf::st_as_sf(points), location = nc, show_data = TRUE, show_label = TRUE
      )
  )
})

test_that("visual: layer_grouped", {
  grouped <- nc_3857
  grouped$group <- rep(c("a", "b"), nrow(grouped) / 2)
  plots <- layer_grouped(data = grouped, groupname_col = "group", basemap = TRUE)
  expect_visual("grouped-a", plots[[1]])
  expect_visual("grouped-b", plots[[2]])
  expect_visual(
    "grouped-stacked",
    ggplot2::ggplot() + layer_grouped(data = grouped, groupname_col = "group", alpha = 0.6)
  )
})

test_that("visual: layer_markers and layer_numbers", {
  basemap <- ggplot2::ggplot() + layer_location_data(data = nc_3857, fill = NA)
  expect_visual(
    "markers-size",
    basemap + layer_markers(data = nc_3857[1:10, ], mapping = ggplot2::aes(size = AREA), make = TRUE)
  )

  categorized <- dplyr::mutate(
    nc,
    category = dplyr::case_when(AREA > 0.15 ~ "larger", AREA <= 0.15 ~ "smaller")
  )
  expect_visual(
    "markers-grouped",
    ggplot2::ggplot() +
      layer_markers(data = categorized, make = TRUE, groupname_col = "category")
  )

  large_nc <- getdata::get_location_data(
    data = nc_3857, fn = ~ dplyr::filter(.x, AREA > 0.2)
  )
  large_nc$number <- 1
  large_nc$dist <- 2
  expect_visual(
    "numbers-roman",
    basemap +
      layer_numbers(
        data = large_nc, mapping = ggplot2::aes(fill = NAME),
        sort = "dist_xmax_ymin", num_style = "Roman", geom = "label", size = 3
      ) +
      ggplot2::guides(fill = "none")
  )
})

test_that("visual: layer_marked", {
  skip_if_not_installed("ggforce")
  expect_visual(
    "marked-circle",
    ggplot2::ggplot() +
      ggplot2::geom_sf(data = nc_3857) +
      layer_marked(data = nc_3857[1:2, ], geom = "circle") +
      ggplot2::theme_void()
  )
})

test_that("visual: layer_icon", {
  skip_if_not_installed("ggsvg")
  skip_if_not_installed("rsvg")
  basemap <- ggplot2::ggplot() +
    ggplot2::theme_void() +
    layer_location_data(data = nc_3857)
  expect_visual(
    "icon-name",
    basemap + layer_icon(data = nc_3857, icon = "point-start", size = 8)
  )
  icons <- nc_3857
  icons$icon <- rep(c("1", "2", "3", "4"), nrow(icons) / 4)
  expect_visual(
    "icon-column",
    basemap + layer_icon(data = icons, iconname_col = "icon", size = 6)
  )
})

test_that("visual: layer_arrow", {
  expect_visual(
    "arrow-segment",
    nc_map + layer_arrow(data = nc, from = c("xmin", "ymin"), to = c("xmid", "ymax"))
  )
  expect_visual(
    "arrow-curve",
    nc_map +
      layer_arrow(
        data = nc, from = c("xmin", "ymin"), to = c("xmid", "ymax"),
        geom = "curve", curvature = 0.25
      )
  )
  skip_if_not_installed("ggarchery")
  expect_visual(
    "arrow-arrowsegment",
    nc_map +
      layer_arrow(
        data = nc, from = c("xmax", "ymin"), to = c("xmid", "ymax"),
        geom = "arrowsegment"
      )
  )
})

test_that("visual: layer_scaled", {
  small_area <- suppressWarnings(sf::st_buffer(sf::st_centroid(nc_3857[1, ]), 500))
  scaled <- suppressWarnings(
    layer_scaled(data = small_area, paper = "letter", scale = "1:1,000,000")
  )
  expect_visual(
    "scaled-letter",
    ggplot2::ggplot() + layer_location_data(data = nc_3857) + scaled
  )
})

test_that("visual: layer_scaled with clip", {
  scaled <- suppressWarnings(
    layer_scaled(data = nc_3857[1, ], paper = "letter", scale = "1:2,000,000", clip = TRUE)
  )
  expect_visual(
    "scaled-clip",
    ggplot2::ggplot() + layer_location_data(data = nc_3857) + scaled
  )
})

test_that("visual: layer_mapbox", {
  # Needs network access and a Mapbox token; tiles change over time, so these
  # baselines can drift without any change to the package.
  skip_if_not_visual()
  skip_if_not_installed("mapboxapi")
  testthat::skip_if_offline("api.mapbox.com")
  testthat::skip_if(
    !nzchar(Sys.getenv("MAPBOX_PUBLIC_TOKEN")) && !nzchar(Sys.getenv("MAPBOX_SECRET_TOKEN")),
    "No Mapbox access token"
  )
  expect_visual(
    "mapbox-light",
    ggplot2::ggplot() +
      layer_mapbox(
        data = nc_3857[1, ], diag_ratio = 0.1,
        style_url = "mapbox://styles/mapbox/light-v10", attribution = FALSE
      )
  )
  expect_visual(
    "mapbox-light-location",
    ggplot2::ggplot() +
      layer_mapbox(
        data = nc_3857[1, ], diag_ratio = 0.1,
        style_url = "mapbox://styles/mapbox/light-v10", attribution = FALSE
      ) +
      layer_location(data = nc_3857[1, ], fill = NA, color = "red", linetype = "solid")
  )
})

test_that("visual: scales, labels, and themes", {
  grouped <- nc
  grouped$group <- rep(c("a", "b"), nrow(grouped) / 2)
  expect_visual(
    "scale-group-data",
    ggplot2::ggplot(grouped) +
      ggplot2::geom_sf(ggplot2::aes(fill = group)) +
      scale_group_data(data = grouped, col = "group")
  )
  expect_visual(
    "labs-ext",
    nc_map + labs_ext(title = "North Carolina", subtitle = "Counties", source_note = "US Census Bureau")
  )
  expect_visual("theme-text", nc_map + labs_ext(title = "A title") + theme_text(font_family = "serif", method = NULL))
  expect_visual(
    "theme-legend",
    ggplot2::ggplot(nc) +
      ggplot2::geom_sf(ggplot2::aes(fill = AREA)) +
      theme_legend(method = NULL)
  )
  expect_visual("theme-margin", nc_map + theme_margin(margin = "wide", method = NULL))
  expect_visual("theme-sf-axis", nc_map + theme_sf_axis())
  expect_visual("theme-grid", nc_map + theme_grid(FALSE))
})

test_that("visual: make_* maps", {
  expect_visual("make-location-map", make_location_map(location = nc_3857[1, ]))
  expect_visual(
    "make-location-map-context",
    make_location_map(
      layer = layer_location(data = nc_3857[1, ], fill = "yellow", alpha = 0.5),
      bg_layer = layer_location_data(data = nc_3857, location = nc_3857[1, ], asp = 8.5 / 5.5, crop = FALSE),
      neatline = layer_neatline(data = nc_3857[1, ], asp = 8.5 / 5.5),
      basemap = TRUE
    )
  )
  skip_if_not_installed("patchwork")
  map <- ggplot2::ggplot(nc_3857[1, ]) + ggplot2::geom_sf()
  expect_visual(
    "make-inset-map",
    make_inset_map(map = map, location = nc_3857[1, ], context = nc_3857)
  )
})
