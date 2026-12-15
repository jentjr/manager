library(testthat)
library(dplyr)

test_that("static Piper plotting uses shared builder", {
  p <- suppressWarnings(
    piper_plot(
      gw,
      grid_interval = 20
    )
  )

  expect_s3_class(
    p,
    "ggplot"
  )

  expect_gt(
    length(p$layers),
    0
  )
})

test_that("animated Piper plotting returns a gganimate object", {
  p <- suppressWarnings(
    piper_animate(
      gw,
      grid_interval = 20
    )
  )

  expect_s3_class(
    p,
    "gganim"
  )
})

test_that("animated Piper plotting accepts grouping", {
  df <- gw |>
    dplyr::mutate(
      monitoring_group = if_else(
        location_id %in%
          c(
            "MW-1",
            "MW-2"
          ),
        "Group A",
        "Group B"
      )
    )

  p <- suppressWarnings(
    piper_animate(
      df,
      shape_col = "monitoring_group"
    )
  )
  expect_s3_class(
    p,
    "gganim"
  )
})

test_that("static and animated Piper plots use the same geometry", {
  static <- suppressWarnings(
    piper_plot(
      gw,
      grid_interval = 25
    )
  )

  animated <- suppressWarnings(
    piper_animate(
      gw,
      grid_interval = 25
    )
  )

  expect_equal(
    static$layers[[1]]$data,
    animated$layers[[1]]$data
  )

  expect_equal(
    static$layers[[2]]$data,
    animated$layers[[2]]$data
  )
})

test_that("animated Piper plot supports size scaling", {
  p <- suppressWarnings(
    piper_animate(
      gw,
      scale_analyte = "tds"
    )
  )
  expect_s3_class(
    p,
    "gganim"
  )
})

test_that("Piper animation reports incomplete chemistry", {
  expect_warning(
    piper_animate(
      gw
    ),
    "2 sample\\(s\\) contained insufficient major-ion chemistry"
  )
})
