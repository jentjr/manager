library(testthat)
library(dplyr)

test_that("Piper theme is valid", {
  theme <- .theme_piper()

  expect_s3_class(
    theme,
    "theme"
  )
})

test_that("Piper chemical labels have finite coordinates", {
  labels <- .piper_chemical_label_positions()

  expect_equal(
    nrow(labels),
    8L
  )

  expect_true(
    all(is.finite(labels$x))
  )

  expect_true(
    all(is.finite(labels$y))
  )
})

test_that("Piper scaling labels use analyte metadata", {
  expect_equal(
    .piper_scale_label("tds"),
    "Total Dissolved Solids (mg/L)"
  )
})

test_that("Piper supports percentage label sizing", {
  p <- suppressWarnings(
    piper_plot(
      gw,
      percentage_label_size = 2
    )
  )

  expect_s3_class(
    p,
    "ggplot"
  )

  expect_no_error(
    ggplot2::ggplot_build(p)
  )
})

test_that("Piper presentation supports scaled points", {
  p <- suppressWarnings(
    piper_plot(
      gw,
      scale_analyte = "tds"
    )
  )

  expect_no_error(
    ggplot2::ggplot_build(p)
  )
})

test_that("Piper framework supports theme and percentage labels", {
  p <- .ggplot_piper(
    grid_interval = 20,
    percentage_label_size = 2.5
  )

  expect_s3_class(
    p,
    "ggplot"
  )

  expect_no_error(
    ggplot2::ggplot_build(p)
  )

  expect_equal(
    length(p$layers),
    3L
  )
})
