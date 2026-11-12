# Visual (vdiffr) tests live outside tests/ on purpose: testthat deletes the
# snapshots of skipped tests during full-package runs, which would wipe local
# baselines. Run them with source("dev/visual-review.R").
# Snapshots are written to dev/visual-tests/_snaps/ (git-ignored).

skip_if_not_visual <- function() {
  testthat::skip_if_not_installed("vdiffr")
}

expect_visual <- function(title, fig) {
  skip_if_not_visual()
  vdiffr::expect_doppelganger(title, fig)
}

visual_nc <- function(crs = NULL) {
  nc <- sf::read_sf(system.file("shape/nc.shp", package = "sf"))
  if (!is.null(crs)) {
    nc <- sf::st_transform(nc, crs)
  }
  nc
}
