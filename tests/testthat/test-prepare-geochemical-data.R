# tests/testthat/test-prepare-geochemical-data.R

make_geo_data <- function() {
  tibble::tibble(
    location_id = c(
      "MW-01",
      "MW-01",
      "MW-01",
      "MW-01",
      "MW-01"
    ),

    sample_date = as.Date(
      c(
        "2024-01-01",
        "2024-01-01",
        "2024-01-01",
        "2024-01-01",
        "2024-01-01"
      )
    ),

    param_name = c(
      "Calcium",
      "Calcium",
      "Magnesium",
      "Sodium",
      "Iron"
    ),

    analysis_result = c(
      100,
      120,
      24,
      10,
      200
    ),

    default_unit = c(
      "mg/L",
      "mg/L",
      "mg/L",
      "mg/L",
      "ug/L"
    )
  )
}

make_geo_schema <- function() {
  env_schema(
    make_geo_data(),
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit
  )
}

test_that("requires env_schema input", {
  expect_error(
    .prepare_geochemical_data(
      tibble::tibble()
    ),
    "env_schema"
  )
})

test_that("filters requested analyte identifiers", {
  out <- .prepare_geochemical_data(
    make_geo_schema(),
    analyte_ids = c(
      "calcium",
      "magnesium"
    )
  )

  expect_setequal(
    unique(out$.analyte_id),
    c(
      "calcium",
      "magnesium"
    )
  )
})

test_that("multiple analyte identifiers are retained", {
  out <- .prepare_geochemical_data(
    make_geo_schema(),
    analyte_ids = c(
      "calcium",
      "magnesium",
      "sodium"
    )
  )

  expect_setequal(
    unique(out$.analyte_id),
    c(
      "calcium",
      "magnesium",
      "sodium"
    )
  )
})

test_that("unknown analyte identifiers return zero rows", {
  out <- .prepare_geochemical_data(
    make_geo_schema(),
    analyte_ids = "imaginary_analyte"
  )

  expect_equal(
    nrow(out),
    0
  )
})

test_that("duplicate analytes are averaged", {
  out <- .prepare_geochemical_data(
    make_geo_schema(),
    analyte_ids = "calcium"
  )

  expect_equal(
    nrow(out),
    1
  )

  expect_equal(
    out$.analysis_result,
    110
  )
})

test_that("aggregation occurs within location and date", {
  x <- dplyr::bind_rows(
    make_geo_data(),

    tibble::tibble(
      location_id = "MW-02",
      sample_date = as.Date(
        "2024-01-01"
      ),
      param_name = "Calcium",
      analysis_result = 200,
      default_unit = "mg/L"
    )
  )

  x <- env_schema(
    x,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit
  )

  out <- .prepare_geochemical_data(
    x,
    analyte_ids = "calcium"
  )

  expect_equal(
    nrow(out),
    2
  )
})

test_that("returns one row per analyte identifier location and date", {
  out <- .prepare_geochemical_data(
    make_geo_schema()
  )

  expect_equal(
    nrow(out),
    dplyr::n_distinct(
      paste(
        out$.analyte_id,
        out$location_id,
        out$sample_date
      )
    )
  )
})

test_that("returns analysis result column", {
  out <- .prepare_geochemical_data(
    make_geo_schema(),
    analyte_ids = "calcium"
  )

  expect_true(
    ".analysis_result" %in%
      names(out)
  )
})

test_that("returns analysis unit column", {
  out <- .prepare_geochemical_data(
    make_geo_schema(),
    analyte_ids = "calcium"
  )

  expect_true(
    ".analysis_unit" %in%
      names(out)
  )
})

test_that("returns analyte_var() column", {
  out <- .prepare_geochemical_data(
    make_geo_schema(),
    analyte_ids = "calcium"
  )

  expect_true(
    analyte_var(make_geo_schema()) %in%
      names(out)
  )
})

test_that("returns analyte identifier column", {
  out <- .prepare_geochemical_data(
    make_geo_schema(),
    analyte_ids = "calcium"
  )

  expect_true(
    ".analyte_id" %in%
      names(out)
  )
})

test_that("analysis units remain standardized", {
  out <- .prepare_geochemical_data(
    make_geo_schema(),
    analyte_ids = "calcium"
  )

  expect_equal(
    length(
      unique(out$.analysis_unit)
    ),
    1
  )
})

test_that("preserves env_schema structure", {
  out <- .prepare_geochemical_data(
    make_geo_schema()
  )

  expect_s3_class(
    out,
    "env_schema"
  )

  expect_no_error(
    validate_env_schema(
      out
    )
  )
})
