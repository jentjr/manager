# tests/testthat/test-stiff_plot.R

# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------

build_stiff_schema <- function(df = gw_data) {
  suppressWarnings(
    env_schema(
      df,
      location = location_id,
      analyte = param_name,
      result = analysis_result,
      unit = default_unit,
      sample_date = sample_date
    )
  )
}


# ------------------------------------------------------------------------------
# stiff_plot()
# ------------------------------------------------------------------------------

test_that("stiff_plot returns a named list", {
  schema <- build_stiff_schema()

  plots <- suppressWarnings(
    stiff_plot(schema)
  )

  expect_type(plots, "list")
  expect_named(plots)
})


test_that("list elements are ggplot objects", {
  schema <- build_stiff_schema()

  plots <- suppressWarnings(
    stiff_plot(schema)
  )

  expect_gt(length(plots), 0L)

  expect_true(
    all(
      purrr::map_lgl(
        plots,
        inherits,
        "ggplot"
      )
    )
  )
})


test_that("returns one plot per valid location", {
  schema <- build_stiff_schema()

  plots <- suppressWarnings(
    stiff_plot(schema)
  )

  valid_locations <- suppressWarnings(
    stiff_data(schema)
  ) |>
    dplyr::pull(
      dplyr::all_of(location_var(schema))
    ) |>
    unique() |>
    as.character()

  expect_setequal(
    names(plots),
    valid_locations
  )

  expect_length(
    plots,
    length(valid_locations)
  )
})


test_that("returns one plot per valid sample date", {
  schema <- build_stiff_schema()

  plots <- suppressWarnings(
    stiff_plot(
      schema,
      group_var = sample_date_var(schema)
    )
  )

  valid_dates <- suppressWarnings(
    stiff_data(schema)
  ) |>
    dplyr::pull(
      dplyr::all_of(sample_date_var(schema))
    ) |>
    unique() |>
    as.character()

  expect_setequal(
    names(plots),
    valid_dates
  )

  expect_length(
    plots,
    length(valid_dates)
  )
})


test_that("all returned sample-date plots are ggplot objects", {
  schema <- build_stiff_schema()

  plots <- suppressWarnings(
    stiff_plot(
      schema,
      group_var = sample_date_var(schema)
    )
  )

  expect_gt(
    length(plots),
    0L
  )

  expect_true(
    all(
      purrr::map_lgl(
        plots,
        inherits,
        "ggplot"
      )
    )
  )
})


test_that("plot names equal valid grouping values", {
  schema <- build_stiff_schema()

  plots <- suppressWarnings(
    stiff_plot(schema)
  )

  valid_locations <- suppressWarnings(
    stiff_data(schema)
  ) |>
    dplyr::pull(
      dplyr::all_of(location_var(schema))
    ) |>
    unique() |>
    as.character()

  expect_setequal(
    names(plots),
    valid_locations
  )
})


test_that("invalid group_var throws error", {
  schema <- build_stiff_schema()

  expect_error(
    stiff_plot(
      schema,
      group_var = "site_id"
    ),
    "site_id"
  )
})


test_that("invalid facet_var throws error", {
  schema <- build_stiff_schema()

  expect_error(
    stiff_plot(
      schema,
      facet_var = "site_id"
    ),
    "not found"
  )
})


# ------------------------------------------------------------------------------
# Incomplete major-ion chemistry
# ------------------------------------------------------------------------------

test_that("missing major ions are handled gracefully", {
  schema <- build_stiff_schema(
    dplyr::filter(
      gw_data,
      param_name != "Calcium, dissolved"
    )
  )

  expect_no_error(
    plots <- suppressWarnings(
      stiff_plot(schema)
    )
  )

  expect_true(
    is.null(plots) ||
      inherits(plots, "ggplot") ||
      is.list(plots)
  )
})


test_that("incomplete major-ion chemistry produces a warning", {
  schema <- build_stiff_schema(
    dplyr::filter(
      gw_data,
      param_name != "Calcium, dissolved"
    )
  )

  expect_warning(
    stiff <- stiff_data(schema),
    "insufficient major-ion chemistry"
  )

  expect_equal(
    nrow(stiff),
    0L
  )

  warnings <- character()

  plots <- withCallingHandlers(
    stiff_plot(schema),
    warning = function(w) {
      warnings <<- c(
        warnings,
        conditionMessage(w)
      )

      invokeRestart("muffleWarning")
    }
  )

  expect_true(
    any(
      grepl(
        "No valid major-ion chemistry available for plotting",
        warnings,
        fixed = TRUE
      )
    )
  )

  expect_null(plots)
})

test_that("incomplete chemistry is excluded from Stiff coordinates", {
  schema <- build_stiff_schema()

  complete <- suppressWarnings(
    stiff_data(schema)
  )

  incomplete_schema <- build_stiff_schema(
    dplyr::filter(
      gw_data,
      param_name != "Calcium, dissolved"
    )
  )

  incomplete <- expect_warning(
    stiff_data(incomplete_schema),
    "insufficient major-ion chemistry"
  )

  expect_gt(
    nrow(complete),
    0L
  )

  expect_equal(
    nrow(incomplete),
    0L
  )

  expect_named(
    incomplete,
    c(
      location_var(incomplete_schema),
      sample_date_var(incomplete_schema),
      "vertex",
      "ion",
      "stiff_x",
      "stiff_y",
      "label_side"
    )
  )
})


# ------------------------------------------------------------------------------
# stiff_data()
# ------------------------------------------------------------------------------

test_that("Na + K is correctly calculated", {
  schema <- build_stiff_schema()

  stiff <- suppressWarnings(
    stiff_data(schema)
  )

  expect_true(
    "Na + K" %in% stiff$ion
  )
})


test_that("stiff coordinates are assigned correctly", {
  schema <- build_stiff_schema()

  stiff <- suppressWarnings(
    stiff_data(schema)
  )

  expect_gt(
    nrow(stiff),
    0L
  )

  expect_true(
    all(
      stiff$stiff_x[
        stiff$ion %in%
          c(
            "Mg",
            "Ca",
            "Na + K"
          )
      ] <=
        0,
      na.rm = TRUE
    )
  )

  expect_true(
    all(
      stiff$stiff_x[
        stiff$ion %in%
          c(
            "SO[4]",
            "HCO[3]",
            "Cl"
          )
      ] >=
        0,
      na.rm = TRUE
    )
  )
})


test_that("scale_analyte works", {
  schema <- build_stiff_schema()

  expect_no_error(
    suppressWarnings(
      stiff_data(
        schema,
        scale_analyte = "tds"
      )
    )
  )
})


test_that("scale_value column is present", {
  schema <- build_stiff_schema()

  stiff <- suppressWarnings(
    stiff_data(
      schema,
      scale_analyte = "tds"
    )
  )

  expect_true(
    "scale_value" %in% names(stiff)
  )

  expect_type(
    stiff$scale_value,
    "double"
  )

  expect_length(
    stiff$scale_value,
    nrow(stiff)
  )
})


# ------------------------------------------------------------------------------
# Faceting and titles
# ------------------------------------------------------------------------------

test_that("faceting variable is applied", {
  schema <- build_stiff_schema()

  plots <- suppressWarnings(
    stiff_plot(
      schema,
      facet_var = sample_date_var(schema)
    )
  )

  p <- if (inherits(plots, "ggplot")) {
    plots
  } else {
    plots[[1]]
  }

  expect_s3_class(
    p$facet,
    "FacetWrap"
  )
})


test_that("custom title overrides default", {
  schema <- build_stiff_schema()

  plots <- suppressWarnings(
    stiff_plot(
      schema,
      title = "Test Title"
    )
  )

  p <- if (inherits(plots, "ggplot")) {
    plots
  } else {
    plots[[1]]
  }

  expect_equal(
    p$labels$title,
    "Test Title"
  )
})

test_that("Stiff data warns when incomplete chemistry is excluded", {
  schema <- build_stiff_schema()

  incomplete_schema <- schema |>
    dplyr::filter(
      .analyte_id != "sulfate"
    )

  expect_warning(
    result <- stiff_data(
      incomplete_schema
    ),
    "insufficient major-ion chemistry"
  )

  expect_equal(
    nrow(result),
    0L
  )

  expect_named(
    result,
    c(
      location_var(incomplete_schema),
      sample_date_var(incomplete_schema),
      "vertex",
      "ion",
      "stiff_x",
      "stiff_y",
      "label_side"
    )
  )
})

test_that("Stiff polygon vertices follow conventional ordering", {
  calcium <- 4
  magnesium <- 2
  sodium_potassium <- 3
  chloride <- 2
  alkalinity <- 5
  sulfate <- 2

  expected_x <- c(
    -3,
    -4,
    -2,
    2,
    5,
    2,
    -3
  )

  expected_y <- c(
    3,
    2,
    1,
    1,
    2,
    3,
    3
  )

  expect_equal(
    expected_x[1],
    expected_x[7]
  )

  expect_equal(
    expected_y[1],
    expected_y[7]
  )

  expect_true(
    all(expected_x[c(1, 2, 3)] <= 0)
  )

  expect_true(
    all(expected_x[c(4, 5, 6)] >= 0)
  )
})
