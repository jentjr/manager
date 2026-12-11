test_that("geochemistry_summary returns expected columns", {
  result <- geochemistry_summary(gw)

  expect_true(all(
    c(
      location_var(gw),
      sample_date_var(gw),

      "calcium",
      "magnesium",
      "sodium",
      "potassium",
      "sodium_potassium",
      "chloride",
      "sulfate",
      "alkalinity",

      "complete_chemistry",

      "total_cations",
      "total_anions",

      "charge_balance_pct",
      "charge_balance_abs",
      "charge_balance_status"
    ) %in%
      names(result)
  ))
})

test_that("geochemistry_summary returns one row per major ion summary", {
  result <- geochemistry_summary(gw)

  major <- major_ions(gw)

  expect_equal(
    nrow(result),
    nrow(major)
  )
})

test_that("geochemistry_summary has unique sample keys", {
  result <- geochemistry_summary(gw)

  expect_equal(
    nrow(result),
    dplyr::n_distinct(
      result[[location_var(gw)]],
      result[[sample_date_var(gw)]]
    )
  )
})

test_that("geochemistry_summary matches major_ions output", {
  summary_df <- geochemistry_summary(gw)

  major_df <- major_ions(gw)

  join_cols <- c(
    location_var(gw),
    sample_date_var(gw)
  )

  joined <- dplyr::left_join(
    summary_df,
    major_df,
    by = join_cols,
    suffix = c(
      "_summary",
      "_major"
    )
  )

  cols <- c(
    "calcium",
    "magnesium",
    "sodium",
    "potassium",
    "sodium_potassium",
    "chloride",
    "sulfate",
    "alkalinity",
    "complete_chemistry"
  )

  purrr::walk(
    cols,
    \(x) {
      expect_equal(
        joined[[paste0(x, "_summary")]],
        joined[[paste0(x, "_major")]]
      )
    }
  )
})

test_that("geochemistry_summary matches charge_balance output", {
  summary_df <- geochemistry_summary(gw)

  balance_df <- charge_balance(gw)

  join_cols <- c(
    location_var(gw),
    sample_date_var(gw)
  )

  joined <- dplyr::left_join(
    summary_df,
    balance_df,
    by = join_cols,
    suffix = c(
      "_summary",
      "_balance"
    )
  )

  cols <- c(
    "total_cations",
    "total_anions",
    "charge_balance_pct",
    "charge_balance_abs",
    "charge_balance_status"
  )

  purrr::walk(
    cols,
    \(x) {
      expect_equal(
        joined[[paste0(x, "_summary")]],
        joined[[paste0(x, "_balance")]]
      )
    }
  )
})

test_that("complete_chemistry is logical", {
  result <- geochemistry_summary(gw)

  expect_type(
    result$complete_chemistry,
    "logical"
  )
})

test_that("complete_chemistry agrees with required major ion availability", {
  result <- geochemistry_summary(gw)

  expected <-
    stats::complete.cases(
      result[,
        c(
          "calcium",
          "magnesium",
          "sodium_potassium",
          "chloride",
          "sulfate",
          "alkalinity"
        )
      ]
    )

  expect_identical(
    result$complete_chemistry,
    expected
  )
})

test_that("charge_balance_abs equals absolute charge_balance_pct", {
  result <- geochemistry_summary(gw)

  expect_equal(
    result$charge_balance_abs,
    abs(result$charge_balance_pct)
  )
})

test_that("charge_balance_status values are valid", {
  result <- geochemistry_summary(gw)

  expect_true(
    all(
      result$charge_balance_status %in%
        c(
          "Incomplete",
          "Excellent",
          "Acceptable",
          "Review"
        )
    )
  )
})

test_that("charge_balance_status classification rules are correct", {
  result <- geochemistry_summary(gw)

  incomplete <- result$charge_balance_status == "Incomplete"

  if (any(incomplete)) {
    expect_true(
      all(
        is.na(
          result$charge_balance_abs[
            incomplete
          ]
        )
      )
    )
  }

  excellent <- result$charge_balance_status == "Excellent"

  if (any(excellent)) {
    expect_true(
      all(
        result$charge_balance_abs[
          excellent
        ] <
          5
      )
    )
  }

  acceptable <- result$charge_balance_status == "Acceptable"

  if (any(acceptable)) {
    expect_true(
      all(
        result$charge_balance_abs[
          acceptable
        ] >=
          5 &
          result$charge_balance_abs[
            acceptable
          ] <
            10
      )
    )
  }

  review <- result$charge_balance_status == "Review"

  if (any(review)) {
    expect_true(
      all(
        result$charge_balance_abs[
          review
        ] >=
          10
      )
    )
  }
})

test_that("geochemistry_summary supports analyte matching modes", {
  expect_s3_class(
    geochemistry_summary(
      gw,
      analyte_matching = "exact"
    ),
    "data.frame"
  )

  expect_s3_class(
    geochemistry_summary(
      gw,
      analyte_matching = "strict"
    ),
    "data.frame"
  )

  expect_s3_class(
    geochemistry_summary(
      gw,
      analyte_matching = "normalized"
    ),
    "data.frame"
  )
})

test_that("data.frame and env_schema methods produce identical analytical results", {
  schema_result <- geochemistry_summary(gw)

  df_result <- geochemistry_summary(
    gw_data,
    location = location_id,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit,
    sample_date = sample_date
  )

  join_cols <- c(
    location_var(gw),
    sample_date_var(gw)
  )

  expect_identical(
    names(schema_result),
    names(df_result)
  )

  joined <- dplyr::left_join(
    schema_result,
    df_result,
    by = join_cols,
    suffix = c(
      "_schema",
      "_df"
    )
  )

  compare_cols <- setdiff(
    names(schema_result),
    join_cols
  )

  purrr::walk(
    compare_cols,
    function(col) {
      expect_equal(
        joined[[paste0(col, "_schema")]],
        joined[[paste0(col, "_df")]]
      )
    }
  )
})
