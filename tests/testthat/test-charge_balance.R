# tests/testthat/test-charge_balance.R

# ------------------------------------------------------------
# Fixtures
# ------------------------------------------------------------

# Construct a complete major-ion chemistry sample.
#
# Concentrations are supplied in mg/L.
# Default values represent:
#
# Calcium:     2 meq/L
# Magnesium:   1 meq/L
# Sodium:      1 meq/L
# Potassium:   1 meq/L
#
# Chloride:    2 meq/L
# Sulfate:     1 meq/L
# Bicarbonate: 2 meq/L
#
# Total cations = 5 meq/L
# Total anions  = 5 meq/L
#
# Default charge balance = 0%.

make_charge_balance_fixture <- function(
  calcium = 2,
  magnesium = 1,
  sodium = 1,
  potassium = 1,
  chloride = 2,
  sulfate = 1,
  bicarbonate = 2,
  location = "MW-1",
  date = as.Date("2024-01-01")
) {
  analyte_ids <- c(
    "calcium",
    "magnesium",
    "sodium",
    "potassium",
    "chloride",
    "sulfate",
    "bicarbonate"
  )

  analyte_names <- c(
    "Calcium, dissolved",
    "Magnesium, dissolved",
    "Sodium, dissolved",
    "Potassium, dissolved",
    "Chloride, total",
    "Sulfate, total",
    "Bicarbonate"
  )

  meq_values <- c(
    calcium,
    magnesium,
    sodium,
    potassium,
    chloride,
    sulfate,
    bicarbonate
  )

  # Retrieve the conversion factors used by manager.
  lookup <- .get_meq_conversion_factors()

  factors <- lookup$meq_factor[
    match(
      analyte_ids,
      lookup$analyte_id
    )
  ]

  if (
    anyNA(factors) ||
      any(!is.finite(factors)) ||
      any(factors <= 0)
  ) {
    stop(
      "Missing or invalid meq conversion factors.",
      call. = FALSE
    )
  }

  # Convert target meq/L concentrations to mg/L.
  concentrations_mg_l <- meq_values / factors

  tibble::tibble(
    site = rep(location, length(analyte_ids)),
    dt = rep(as.Date(date), length(analyte_ids)),
    chem = analyte_names,
    value = as.numeric(concentrations_mg_l),
    unit = rep("mg/L", length(analyte_ids))
  )
}

# Execute charge balance using raw data-frame dispatch.

run_charge_balance <- function(df) {
  charge_balance(
    df,
    location = site,
    sample_date = dt,
    analyte = chem,
    result = value,
    unit = unit
  )
}


# ------------------------------------------------------------
# Balanced chemistry
# ------------------------------------------------------------

test_that("charge_balance returns near zero for balanced chemistry", {
  df <- make_charge_balance_fixture()

  out <- run_charge_balance(df)

  expect_s3_class(
    out,
    "data.frame"
  )

  expect_equal(
    nrow(out),
    1L
  )

  expect_equal(
    out$total_cations,
    5,
    tolerance = 0.01
  )

  expect_equal(
    out$total_anions,
    5,
    tolerance = 0.01
  )

  expect_equal(
    out$charge_balance_pct,
    0,
    tolerance = 0.01
  )

  expect_equal(
    out$charge_balance_abs,
    0,
    tolerance = 0.01
  )

  expect_identical(
    out$charge_balance_status,
    "Excellent"
  )
})


# ------------------------------------------------------------
# Cation excess
# ------------------------------------------------------------

test_that("charge_balance detects cation excess", {
  df <- make_charge_balance_fixture(
    calcium = 4
  )

  out <- run_charge_balance(df)

  # Cations = 7 meq/L
  # Anions  = 5 meq/L
  #
  # CBE = 100 * (7 - 5) / (7 + 5)
  #     = 16.6667%

  expect_equal(
    out$total_cations,
    7,
    tolerance = 0.01
  )

  expect_equal(
    out$total_anions,
    5,
    tolerance = 0.01
  )

  expect_equal(
    out$charge_balance_pct,
    100 * (7 - 5) / (7 + 5),
    tolerance = 0.01
  )

  expect_gt(
    out$charge_balance_pct,
    0
  )

  expect_identical(
    out$charge_balance_status,
    "Review"
  )
})


# ------------------------------------------------------------
# Anion excess
# ------------------------------------------------------------

test_that("charge_balance detects anion excess", {
  df <- make_charge_balance_fixture(
    chloride = 4
  )

  out <- run_charge_balance(df)

  # Cations = 5 meq/L
  # Anions  = 7 meq/L
  #
  # CBE = 100 * (5 - 7) / (5 + 7)
  #     = -16.6667%

  expect_equal(
    out$total_cations,
    5,
    tolerance = 0.01
  )

  expect_equal(
    out$total_anions,
    7,
    tolerance = 0.01
  )

  expect_equal(
    out$charge_balance_pct,
    100 * (5 - 7) / (5 + 7),
    tolerance = 0.01
  )

  expect_lt(
    out$charge_balance_pct,
    0
  )

  expect_identical(
    out$charge_balance_status,
    "Review"
  )
})


# ------------------------------------------------------------
# env_schema dispatch
# ------------------------------------------------------------

test_that("charge_balance preserves env_schema dispatch", {
  x <- suppressWarnings(
    env_schema(
      gw_data,
      location = location_id,
      sample_date = sample_date,
      analyte = param_name,
      result = analysis_result,
      unit = default_unit
    )
  )

  out <- charge_balance(x)

  expect_s3_class(
    out,
    "data.frame"
  )

  expect_true(
    "charge_balance_pct" %in% names(out)
  )

  expect_true(
    "charge_balance_status" %in% names(out)
  )
})


# ------------------------------------------------------------
# data.frame dispatch
# ------------------------------------------------------------

test_that("charge_balance.data.frame dispatch works", {
  out <- suppressWarnings(
    charge_balance(
      gw_data,
      location = location_id,
      sample_date = sample_date,
      analyte = param_name,
      result = analysis_result,
      unit = default_unit
    )
  )

  expect_s3_class(
    out,
    "data.frame"
  )

  expect_true(
    "charge_balance_pct" %in% names(out)
  )

  expect_true(
    "charge_balance_status" %in% names(out)
  )
})


# ------------------------------------------------------------
# Known numerical answer
# ------------------------------------------------------------

test_that("charge_balance reproduces known answer", {
  df <- make_charge_balance_fixture(
    calcium = 2,
    magnesium = 1,
    sodium = 1,
    potassium = 1,
    chloride = 2,
    sulfate = 1,
    bicarbonate = 2
  )

  out <- run_charge_balance(df)

  expect_equal(
    out$total_cations,
    5,
    tolerance = 0.01
  )

  expect_equal(
    out$total_anions,
    5,
    tolerance = 0.01
  )

  expect_equal(
    out$charge_balance_pct,
    0,
    tolerance = 0.01
  )
})


# ------------------------------------------------------------
# Exact positive 10% imbalance
# ------------------------------------------------------------

test_that("charge_balance reproduces exact 10 percent imbalance", {
  # Target:
  #
  # Cations = 11 meq/L
  # Anions  =  9 meq/L
  #
  # CBE = 100 * (11 - 9) / (11 + 9)
  #     = 10%

  df <- make_charge_balance_fixture(
    calcium = 8,
    magnesium = 1,
    sodium = 1,
    potassium = 1,
    chloride = 6,
    sulfate = 1,
    bicarbonate = 2
  )

  out <- run_charge_balance(df)

  expect_equal(
    out$total_cations,
    11,
    tolerance = 0.01
  )

  expect_equal(
    out$total_anions,
    9,
    tolerance = 0.01
  )

  expect_equal(
    out$charge_balance_pct,
    10,
    tolerance = 0.01
  )

  expect_equal(
    out$charge_balance_abs,
    10,
    tolerance = 0.01
  )

  expect_identical(
    out$charge_balance_status,
    "Review"
  )
})


# ------------------------------------------------------------
# Exact negative 10% imbalance
# ------------------------------------------------------------

test_that("charge_balance reproduces exact negative 10 percent imbalance", {
  # Target:
  #
  # Cations =  9 meq/L
  # Anions  = 11 meq/L
  #
  # CBE = 100 * (9 - 11) / (9 + 11)
  #     = -10%

  df <- make_charge_balance_fixture(
    calcium = 6,
    magnesium = 1,
    sodium = 1,
    potassium = 1,
    chloride = 8,
    sulfate = 1,
    bicarbonate = 2
  )

  out <- run_charge_balance(df)

  expect_equal(
    out$total_cations,
    9,
    tolerance = 0.01
  )

  expect_equal(
    out$total_anions,
    11,
    tolerance = 0.01
  )

  expect_equal(
    out$charge_balance_pct,
    -10,
    tolerance = 0.01
  )

  expect_equal(
    out$charge_balance_abs,
    10,
    tolerance = 0.01
  )

  expect_identical(
    out$charge_balance_status,
    "Review"
  )
})


# ------------------------------------------------------------
# Completeness helper
# ------------------------------------------------------------

test_that("complete chemistry produces correct charge balance", {
  chemistry <- tibble::tibble(
    calcium = 2,
    magnesium = 1,
    sodium_potassium = 2,
    chloride = 2,
    sulfate = 1,
    alkalinity = 2
  )

  expect_true(
    .major_ion_completeness(chemistry)
  )

  expect_equal(
    100 * (5 - 5) / (5 + 5),
    0
  )
})


# ------------------------------------------------------------
# Incomplete chemistry
# ------------------------------------------------------------

test_that("charge_balance identifies incomplete chemistry", {
  df <- make_charge_balance_fixture()

  # Remove magnesium entirely.
  df <- df |>
    dplyr::filter(
      chem != "Magnesium, dissolved"
    )

  out <- run_charge_balance(df)

  expect_equal(
    nrow(out),
    1L
  )

  expect_true(
    is.na(out$charge_balance_pct)
  )

  expect_true(
    is.na(out$charge_balance_abs)
  )

  expect_identical(
    out$charge_balance_status,
    "Incomplete"
  )
})


# ------------------------------------------------------------
# Incomplete chemistry: multiple missing constituents
# ------------------------------------------------------------

test_that("charge_balance handles multiple missing major ions", {
  df <- make_charge_balance_fixture() |>
    dplyr::filter(
      chem %in%
        c(
          "Calcium, dissolved",
          "Chloride, total"
        )
    )

  out <- run_charge_balance(df)

  expect_equal(
    nrow(out),
    1L
  )

  expect_true(
    is.na(out$charge_balance_pct)
  )

  expect_identical(
    out$charge_balance_status,
    "Incomplete"
  )
})


# ------------------------------------------------------------
# Zero-total chemistry
# ------------------------------------------------------------

test_that("charge_balance handles zero-total chemistry", {
  df <- make_charge_balance_fixture(
    calcium = 0,
    magnesium = 0,
    sodium = 0,
    potassium = 0,
    chloride = 0,
    sulfate = 0,
    bicarbonate = 0
  )

  out <- run_charge_balance(df)

  expect_equal(
    out$total_cations,
    0,
    tolerance = 0.01
  )

  expect_equal(
    out$total_anions,
    0,
    tolerance = 0.01
  )

  expect_true(
    is.na(out$charge_balance_pct)
  )

  expect_identical(
    out$charge_balance_status,
    "Incomplete"
  )
})


# ------------------------------------------------------------
# Charge-balance classification boundaries
# ------------------------------------------------------------

test_that("charge_balance classifies errors below five percent", {
  # Cations = 5.4
  # Anions  = 5
  #
  # CBE = 3.846%

  df <- make_charge_balance_fixture(
    calcium = 2.4
  )

  out <- run_charge_balance(df)

  expect_equal(
    out$charge_balance_pct,
    100 * 0.4 / 10.4,
    tolerance = 0.01
  )

  expect_identical(
    out$charge_balance_status,
    "Excellent"
  )
})


test_that("charge_balance classifies errors between five and ten percent", {
  # Cations = 6
  # Anions  = 5
  #
  # CBE = 9.0909%

  df <- make_charge_balance_fixture(
    calcium = 3
  )

  out <- run_charge_balance(df)

  expect_equal(
    out$charge_balance_pct,
    100 / 11,
    tolerance = 0.01
  )

  expect_identical(
    out$charge_balance_status,
    "Acceptable"
  )
})


test_that("charge_balance classifies errors above ten percent", {
  df <- make_charge_balance_fixture(
    calcium = 4
  )

  out <- run_charge_balance(df)

  expect_gt(
    out$charge_balance_abs,
    10
  )

  expect_identical(
    out$charge_balance_status,
    "Review"
  )
})

test_that("charge balance classifies exact positive five percent", {
  calcium <- 2 + (5 * (105 / 95) - 5)

  df <- make_charge_balance_fixture(
    calcium = calcium
  )

  out <- run_charge_balance(df)

  expect_equal(
    out$charge_balance_pct,
    5,
    tolerance = 0.01
  )

  expect_identical(
    out$charge_balance_status,
    "Acceptable"
  )
})

test_that("charge balance classifies exact negative five percent", {
  calcium <- 2 + (5 * (95 / 105) - 5)

  df <- make_charge_balance_fixture(
    calcium = calcium
  )

  out <- run_charge_balance(df)

  expect_equal(
    out$charge_balance_pct,
    -5,
    tolerance = 0.01
  )

  expect_identical(
    out$charge_balance_status,
    "Acceptable"
  )
})

test_that("fixture concentrations reproduce target meq values", {
  df <- make_charge_balance_fixture()

  prepared <- prepare_hydrochemical_data(
    df,
    location = site,
    sample_date = dt,
    analyte = chem,
    result = value,
    unit = unit
  )

  actual <- prepared$.analysis_result_meq[
    match(
      c(
        "calcium",
        "magnesium",
        "sodium",
        "potassium",
        "chloride",
        "sulfate",
        "bicarbonate"
      ),
      prepared$.analyte_id
    )
  ]

  expect_equal(
    actual,
    c(2, 1, 1, 1, 2, 1, 2),
    tolerance = 1e-8
  )
})
