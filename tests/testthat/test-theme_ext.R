test_that("theme_text works", {
  theme <- theme_text(font_family = "serif", color = "gray20")
  expect_s3_class(theme, "gg")
  expect_equal(theme$plot.title@family, "serif")
  expect_equal(theme$axis.text@colour, "gray20")
})

test_that("theme_margin works", {
  theme <- theme_margin()
  expect_s3_class(theme, "gg")
  expect_false(is.null(theme$plot.margin))
})

test_that("theme_legend works", {
  theme <- theme_legend()
  expect_s3_class(theme, "gg")
  expect_equal(theme$legend.position, "inside")
  expect_equal(theme$legend.title@face, "bold")
})

test_that("theme helpers apply set, update, and replace methods", {
  old <- ggplot2::get_theme()
  withr::defer(ggplot2::set_theme(old))

  ggplot2::set_theme(ggplot2::theme_grey())
  theme_legend(method = "update")
  expect_equal(ggplot2::get_theme()$legend.title@face, "bold")
  # update keeps the rest of the active theme
  expect_false(is.null(ggplot2::get_theme()$panel.grid))

  ggplot2::set_theme(ggplot2::theme_grey())
  theme_legend(method = "replace")
  expect_equal(ggplot2::get_theme()$legend.title@face, "bold")

  ggplot2::set_theme(ggplot2::theme_grey())
  theme_legend(method = "set")
  expect_equal(ggplot2::get_theme()$legend.position, "inside")
})
