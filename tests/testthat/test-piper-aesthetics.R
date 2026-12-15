library(testthat)
library(dplyr)

# --------------------------------------------------
# Fixture
# --------------------------------------------------

piper_aesthetic_fixture <- function() {
  gw |>
    dplyr::mutate(
      monitoring_group = dplyr::if_else(
        location_id %in% c("MW-1", "MW-2"),
        "Background",
        "Downgradient"
      ),
      sampling_period = format(
        sample_date,
        "%Y"
      )
    )
}

# --------------------------------------------------
# Color and shape
# --------------------------------------------------

test_that("Piper supports independent color and shape mappings", {
  df <- piper_aesthetic_fixture()

  p <- suppressWarnings(
    piper_plot(
      df,
      color_col = "monitoring_group",
      shape_col = "sampling_period"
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

test_that("Piper supports numeric color mappings", {
  df <- piper_aesthetic_fixture() |>
    dplyr::mutate(
      numeric_group = as.numeric(
        factor(location_id)
      )
    )

  p <- suppressWarnings(
    piper_plot(
      df,
      color_col = "numeric_group"
    )
  )

  expect_no_error(
    ggplot2::ggplot_build(p)
  )
})

# --------------------------------------------------
# Sample-level metadata
# --------------------------------------------------

test_that("Piper rejects conflicting sample-level metadata", {
  df <- piper_aesthetic_fixture()

  first_location <- df$location_id[1]
  first_date <- df$sample_date[1]

  idx <- which(
    df$location_id == first_location &
      df$sample_date == first_date
  )

  expect_gt(length(idx), 1L)

  df$monitoring_group[idx[1]] <- "Other"

  expect_error(
    suppressWarnings(
      piper_plot(
        df,
        color_col = "monitoring_group"
      )
    ),
    "conflicting values"
  )
})

test_that("Piper aesthetic joins preserve sample counts", {
  df <- piper_aesthetic_fixture()

  original <- suppressWarnings(
    piper_data(df)
  )

  prepared <- suppressWarnings(
    .prepare_piper_plot_data(
      df = df,
      x_cation = "calcium",
      y_cation = "magnesium",
      z_cation = c("sodium", "potassium"),
      x_anion = "chloride",
      y_anion = "bicarbonate",
      z_anion = "sulfate",
      color_col = "monitoring_group",
      shape_col = "sampling_period"
    )
  )

  expect_equal(
    nrow(prepared),
    nrow(original)
  )
})

# --------------------------------------------------
# Size scaling
# --------------------------------------------------

test_that("Piper supports analyte-based size scaling", {
  p <- suppressWarnings(
    piper_plot(
      gw,
      scale_analyte = "tds",
      point_size = 3,
      max_point_size = 8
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

test_that("Piper rejects invalid point sizes", {
  expect_error(
    suppressWarnings(
      piper_plot(
        gw,
        point_size = -1
      )
    ),
    "point_size"
  )

  expect_error(
    suppressWarnings(
      piper_plot(
        gw,
        max_point_size = 0
      )
    ),
    "max_point_size"
  )
})

# --------------------------------------------------
# Animation
# --------------------------------------------------

test_that("Piper animation supports aesthetic mappings", {
  df <- piper_aesthetic_fixture()

  p <- suppressWarnings(
    piper_animate(
      df,
      color_col = "monitoring_group",
      shape_col = "sampling_period",
      scale_analyte = "tds"
    )
  )

  expect_s3_class(
    p,
    "gganim"
  )
})

test_that("Piper applies identical size scaling across all fields", {
  p <- suppressWarnings(
    piper_plot(
      gw,
      scale_analyte = "tds"
    )
  )

  built <- ggplot2::ggplot_build(p)

  point_layers <- which(
    vapply(
      p$layers,
      function(layer) {
        inherits(
          layer$geom,
          "GeomPoint"
        )
      },
      logical(1)
    )
  )

  expect_equal(
    length(point_layers),
    3L
  )

  sizes <- lapply(
    point_layers,
    function(i) {
      built$data[[i]]$size
    }
  )

  expect_equal(
    sizes[[1]],
    sizes[[2]]
  )

  expect_equal(
    sizes[[2]],
    sizes[[3]]
  )
})

test_that("Piper supports more than six shape categories", {
  df <- piper_aesthetic_fixture()

  p <- suppressWarnings(
    piper_plot(
      df,
      shape_col = "sampling_period"
    )
  )

  expect_no_warning(
    ggplot2::ggplot_build(p)
  )
})

test_that("Piper supports missing shape categories", {
  df <- piper_aesthetic_fixture()

  df$sampling_period[
    df$location_id == "MW-1"
  ] <- NA_character_

  p <- suppressWarnings(
    piper_plot(
      df,
      shape_col = "sampling_period"
    )
  )

  expect_no_error(
    ggplot2::ggplot_build(p)
  )
})
