# tests/testthat/test-trend-summary.R

# -------------------------------------------------------------------------
# Deterministic fixtures
# -------------------------------------------------------------------------

make_trend_fixture <- function(
  values,
  censored = rep(FALSE, length(values)),
  location = "MW-1",
  analyte = "Nitrate",
  start_date = as.Date("2020-01-01")
) {
  stopifnot(
    length(values) == length(censored),
    is.numeric(values),
    is.logical(censored)
  )

  n <- length(values)

  # Exactly 365 days between observations.
  # This makes expected Sen slopes independently calculable.
  dates <- start_date + 365 * seq.int(0L, length.out = n)

  df <- tibble::tibble(
    location = location,
    analyte = analyte,
    sample_date = dates,
    result = values,
    qualifier = ifelse(censored, "U", "")
  )

  env_schema(
    df,
    location = location,
    sample_date = sample_date,
    analyte = analyte,
    result = result,
    reporting_flag = qualifier
  )
}


make_increasing_trend <- function() {
  make_trend_fixture(
    values = as.numeric(1:20)
  )
}


make_decreasing_trend <- function() {
  make_trend_fixture(
    values = as.numeric(20:1)
  )
}


make_nonsignificant_increasing_trend <- function() {
  make_trend_fixture(
    values = c(2, 1, 4, 3, 5)
  )
}


make_nonsignificant_decreasing_trend <- function() {
  make_trend_fixture(
    values = c(4, 5, 2, 3, 1)
  )
}


make_constant_trend <- function() {
  make_trend_fixture(
    values = rep(5, 10)
  )
}


make_censored_trend <- function() {
  make_trend_fixture(
    values = as.numeric(1:10),
    censored = c(
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE
    ),
    analyte = "Nitrate"
  )
}


make_insufficient_trend <- function() {
  make_trend_fixture(
    values = c(1, 2)
  )
}


# -------------------------------------------------------------------------
# Known reference values
# -------------------------------------------------------------------------

expected_trend_results <- list(
  increasing = list(
    slope = 1 / 365,
    tau = 1,
    direction = "Increasing",
    classification = "Significant increase"
  ),

  decreasing = list(
    slope = -1 / 365,
    tau = -1,
    direction = "Decreasing",
    classification = "Significant decrease"
  ),

  nonsignificant_increasing = list(
    slope = 0.875 / 365,
    S = 6,
    tau = 0.6,
    direction = "Increasing",
    classification = "No significant trend"
  ),

  nonsignificant_decreasing = list(
    slope = -0.875 / 365,
    S = -6,
    tau = -0.6,
    direction = "Decreasing",
    classification = "No significant trend"
  )
)


# -------------------------------------------------------------------------
# Structure
# -------------------------------------------------------------------------

test_that("trend_summary returns expected columns", {
  out <- trend_summary(
    make_increasing_trend()
  )

  required <- c(
    "n",
    "first_date",
    "last_date",
    "date_range_days",
    "date_range_years",
    "sampling_frequency",
    "minimum_concentration",
    "median_concentration",
    "mean_concentration",
    "maximum_concentration",
    "standard_deviation",
    "coefficient_of_variation",
    "trend_method",
    "censored_method",
    "slope",
    "p_value",
    "conf_low",
    "conf_high",
    "significant",
    "trend_direction",
    "trend_classification"
  )

  expect_s3_class(out, "tbl_df")

  expect_true(
    all(required %in% names(out))
  )

  expect_type(
    out$trend_direction,
    "character"
  )

  expect_type(
    out$trend_classification,
    "character"
  )

  expect_type(
    out$significant,
    "logical"
  )
})


# -------------------------------------------------------------------------
# Known significant increasing trend
# -------------------------------------------------------------------------

test_that("Mann-Kendall identifies a significant increasing trend", {
  df <- make_increasing_trend()

  out <- trend_summary(
    df,
    method = "mann_kendall"
  )

  expected <- expected_trend_results$increasing

  expect_equal(
    out$slope,
    expected$slope,
    tolerance = 1e-10
  )

  expect_lt(
    out$p_value,
    0.05
  )

  expect_true(
    out$significant
  )

  expect_equal(
    out$trend_direction,
    expected$direction
  )

  expect_equal(
    out$trend_classification,
    expected$classification
  )

  expect_equal(
    out$censored_method,
    "as_reported"
  )
})


# -------------------------------------------------------------------------
# Known significant decreasing trend
# -------------------------------------------------------------------------

test_that("Mann-Kendall identifies a significant decreasing trend", {
  df <- make_decreasing_trend()

  out <- trend_summary(
    df,
    method = "mann_kendall"
  )

  expected <- expected_trend_results$decreasing

  expect_equal(
    out$slope,
    expected$slope,
    tolerance = 1e-10
  )

  expect_lt(
    out$p_value,
    0.05
  )

  expect_true(
    out$significant
  )

  expect_equal(
    out$trend_direction,
    expected$direction
  )

  expect_equal(
    out$trend_classification,
    expected$classification
  )
})


# -------------------------------------------------------------------------
# Known nonsignificant increasing trend
# -------------------------------------------------------------------------

test_that("nonsignificant positive Sen slope preserves increasing direction", {
  df <- make_nonsignificant_increasing_trend()

  expect_warning(
    out <- trend_summary(
      df,
      method = "mann_kendall"
    ),
    "Sample size too small"
  )

  expected <-
    expected_trend_results$nonsignificant_increasing

  expect_equal(
    out$slope,
    expected$slope,
    tolerance = 1e-10
  )

  expect_gt(
    out$slope,
    0
  )

  expect_gt(
    out$p_value,
    0.05
  )

  expect_false(
    out$significant
  )

  expect_equal(
    out$trend_direction,
    expected$direction
  )

  expect_equal(
    out$trend_classification,
    expected$classification
  )
})


# -------------------------------------------------------------------------
# Known nonsignificant decreasing trend
# -------------------------------------------------------------------------

test_that("nonsignificant negative Sen slope preserves decreasing direction", {
  df <- make_nonsignificant_decreasing_trend()

  expect_warning(
    out <- trend_summary(
      df,
      method = "mann_kendall"
    ),
    "Sample size too small"
  )

  expected <-
    expected_trend_results$nonsignificant_decreasing

  expect_equal(
    out$slope,
    expected$slope,
    tolerance = 1e-10
  )

  expect_lt(
    out$slope,
    0
  )

  expect_gt(
    out$p_value,
    0.05
  )

  expect_false(
    out$significant
  )

  expect_equal(
    out$trend_direction,
    expected$direction
  )

  expect_equal(
    out$trend_classification,
    expected$classification
  )
})


# -------------------------------------------------------------------------
# Independent Kendall reference statistics
# -------------------------------------------------------------------------

test_that("kendall_trend reproduces known Kendall statistics", {
  increasing <- kendall_trend(
    make_nonsignificant_increasing_trend(),
    ci.slope = FALSE
  )

  decreasing <- kendall_trend(
    make_nonsignificant_decreasing_trend(),
    ci.slope = FALSE
  )

  expect_equal(
    unname(increasing$S),
    6
  )

  expect_equal(
    unname(decreasing$S),
    -6
  )

  expect_equal(
    unname(increasing$estimate[["tau"]]),
    0.6,
    tolerance = 1e-10
  )

  expect_equal(
    unname(decreasing$estimate[["tau"]]),
    -0.6,
    tolerance = 1e-10
  )

  expect_equal(
    unname(increasing$estimate[["slope"]]),
    0.875 / 365,
    tolerance = 1e-10
  )

  expect_equal(
    unname(decreasing$estimate[["slope"]]),
    -0.875 / 365,
    tolerance = 1e-10
  )
})


# -------------------------------------------------------------------------
# Mann-Kendall confidence intervals
# -------------------------------------------------------------------------

test_that("Mann-Kendall returns slope confidence intervals", {
  out <- trend_summary(
    make_increasing_trend(),
    method = "mann_kendall",
    conf.level = 0.95
  )

  expect_false(
    is.na(out$conf_low)
  )

  expect_false(
    is.na(out$conf_high)
  )

  expect_lte(
    out$conf_low,
    out$slope
  )

  expect_gte(
    out$conf_high,
    out$slope
  )
})


test_that("small-sample Mann-Kendall returns unavailable slope CI", {
  out <- suppressWarnings(
    trend_summary(
      make_nonsignificant_increasing_trend(),
      method = "mann_kendall"
    )
  )

  expect_equal(
    out$trend_direction,
    "Increasing"
  )

  expect_gt(
    out$p_value,
    0.05
  )

  expect_false(
    out$significant
  )

  expect_true(
    is.na(out$conf_low)
  )

  expect_true(
    is.na(out$conf_high)
  )
})

test_that("Mann-Kendall reproduces known slope confidence intervals", {
  df <- gw |>
    dplyr::filter(
      location_id == "MW-1",
      param_name == "Total Dissolved Solids"
    )

  out <- trend_summary(
    df,
    method = "mann_kendall",
    conf.level = 0.95
  )

  expect_equal(
    unname(out$slope),
    -0.022229339,
    tolerance = 1e-7
  )

  expect_equal(
    unname(out$p_value),
    0.28432171,
    tolerance = 1e-7
  )

  expect_equal(
    unname(out$conf_low),
    -0.053809996,
    tolerance = 1e-7
  )

  expect_equal(
    unname(out$conf_high),
    0.040591459,
    tolerance = 1e-7
  )

  expect_lte(
    out$conf_low,
    0
  )

  expect_gte(
    out$conf_high,
    0
  )

  expect_false(
    out$significant
  )

  expect_equal(
    out$trend_classification,
    "No significant trend"
  )
})
# -------------------------------------------------------------------------
# Date-origin invariance
# -------------------------------------------------------------------------

test_that("Mann-Kendall is invariant to date-origin shifts", {
  original <- make_nonsignificant_increasing_trend()

  shifted <- original

  shifted$sample_date <-
    shifted$sample_date + 3650

  expect_warning(
    out_original <- trend_summary(
      original,
      method = "mann_kendall"
    ),
    "Sample size too small"
  )

  expect_warning(
    out_shifted <- trend_summary(
      shifted,
      method = "mann_kendall"
    ),
    "Sample size too small"
  )

  expect_equal(
    out_original$slope,
    out_shifted$slope,
    tolerance = 1e-10
  )

  expect_equal(
    out_original$p_value,
    out_shifted$p_value,
    tolerance = 1e-10
  )

  expect_equal(
    out_original$trend_direction,
    out_shifted$trend_direction
  )

  expect_equal(
    out_original$trend_classification,
    out_shifted$trend_classification
  )
})


# -------------------------------------------------------------------------
# Insufficient observations
# -------------------------------------------------------------------------

test_that("fewer than three observations return missing trend statistics", {
  out <- trend_summary(
    make_insufficient_trend()
  )

  expect_true(
    is.na(out$slope)
  )

  expect_true(
    is.na(out$p_value)
  )

  expect_true(
    is.na(out$significant)
  )

  expect_true(
    is.na(out$trend_direction)
  )

  expect_equal(
    out$trend_classification,
    "Not evaluated"
  )
})


# -------------------------------------------------------------------------
# Constant concentrations
# -------------------------------------------------------------------------

test_that("constant concentrations return missing trend statistics", {
  out <- trend_summary(
    make_constant_trend()
  )

  expect_true(
    is.na(out$slope)
  )

  expect_true(
    is.na(out$p_value)
  )

  expect_true(
    is.na(out$significant)
  )

  expect_true(
    is.na(out$trend_direction)
  )
})


# -------------------------------------------------------------------------
# Censored Kendall
# -------------------------------------------------------------------------

test_that("automatic selection uses cenken for censored observations", {
  out <- trend_summary(
    make_censored_trend(),
    method = "mann_kendall",
    censored_method = "auto"
  )

  expect_equal(
    out$censored_method,
    "cenken"
  )

  expect_true(
    is.finite(out$slope)
  )

  expect_true(
    is.finite(out$p_value)
  )

  expect_gt(
    out$slope,
    0
  )

  expect_equal(
    out$trend_direction,
    "Increasing"
  )

  expect_true(
    is.na(out$conf_low)
  )

  expect_true(
    is.na(out$conf_high)
  )
})


test_that("as_reported rejects censored observations", {
  expect_error(
    trend_summary(
      make_censored_trend(),
      censored_method = "as_reported"
    ),
    "cannot be used"
  )
})


test_that("linear regression rejects censored observations", {
  expect_error(
    trend_summary(
      make_censored_trend(),
      method = "lm"
    ),
    "not supported for censored data"
  )
})


# -------------------------------------------------------------------------
# Grouped behavior
# -------------------------------------------------------------------------

test_that("trend_summary respects upstream grouping", {
  increasing <- make_increasing_trend()

  decreasing <- make_decreasing_trend()

  decreasing$location <- "MW-2"

  combined <- dplyr::bind_rows(
    increasing,
    decreasing
  )

  out <- combined |>
    dplyr::group_by(location) |>
    trend_summary()

  expect_equal(
    nrow(out),
    2L
  )

  expect_setequal(
    out$location,
    c("MW-1", "MW-2")
  )

  expect_equal(
    out$trend_direction[
      out$location == "MW-1"
    ],
    "Increasing"
  )

  expect_equal(
    out$trend_direction[
      out$location == "MW-2"
    ],
    "Decreasing"
  )

  expect_true(
    all(out$significant)
  )
})


# -------------------------------------------------------------------------
# Method consistency
# -------------------------------------------------------------------------

test_that("trend_summary and kendall_trend agree", {
  df <- make_nonsignificant_increasing_trend()

  expect_warning(
    summary_result <- trend_summary(
      df,
      method = "mann_kendall"
    ),
    "Sample size too small"
  )

  kendall_result <- kendall_trend(df, ci.slope = FALSE)

  expect_equal(
    summary_result$slope,
    unname(
      kendall_result$estimate[["slope"]]
    ),
    tolerance = 1e-10
  )

  expect_equal(
    unname(summary_result$p_value),
    unname(kendall_result$p.value),
    tolerance = 1e-10
  )
})
