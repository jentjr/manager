test_that("decision metrics exclude unusable observations", {
  df <- tibble::tibble(
    analysis_result = c(
      1,
      2,
      3,
      4,
      5,
      NA,
      Inf,
      8
    ),
    censored = c(
      FALSE,
      FALSE,
      TRUE,
      FALSE,
      TRUE,
      FALSE,
      FALSE,
      NA
    )
  )

  metrics <- .compute_decision_metrics(
    df,
    result_col = "analysis_result",
    censored_col = "censored"
  )

  expect_equal(metrics$n_used, 5)
  expect_equal(metrics$n_detect, 3)
  expect_equal(metrics$n_censored, 2)
  expect_equal(metrics$percent_censored, 40)
})


test_that("zero usable observations produce undefined censoring", {
  df <- tibble::tibble(
    analysis_result = c(NA_real_, Inf),
    censored = c(FALSE, TRUE)
  )

  metrics <- .compute_decision_metrics(
    df,
    "analysis_result",
    "censored"
  )

  expect_equal(metrics$n_used, 0)
  expect_equal(metrics$n_detect, 0)
  expect_true(is.na(metrics$percent_censored))
})


test_that("guidance profiles change censoring classification", {
  default <- statistical_decision(
    percent_censored = 20,
    n_used = 10,
    n_detect = 8,
    profile = guidance_profile("epa_unified")
  )

  conservative <- statistical_decision(
    percent_censored = 20,
    n_used = 10,
    n_detect = 8,
    profile = guidance_profile("conservative")
  )

  expect_equal(
    default$censoring_class,
    "moderate_censoring"
  )

  expect_equal(
    conservative$censoring_class,
    "moderate_censoring"
  )
})


test_that("grouped decisions preserve analytical strata", {
  df <- tibble::tibble(
    analyte = rep(c("A", "B"), each = 10),
    analysis_result = seq_len(20),
    censored = c(
      rep(FALSE, 10),
      rep(TRUE, 5),
      rep(FALSE, 5)
    )
  ) |>
    dplyr::group_by(analyte)

  result <- derive_decision(df)

  expect_s3_class(result, "grouped_df")
  expect_equal(nrow(result), 2)

  expect_equal(
    result$n_used,
    c(10, 10)
  )

  expect_equal(
    result$percent_censored,
    c(0, 50)
  )
})


test_that("derived analytical columns can be selected", {
  df <- tibble::tibble(
    analysis_result = c(1, 2, 3, 4),
    .boxcox_transform = c(0, 1, 2, NA),
    censored = rep(FALSE, 4)
  )

  result <- derive_decision(
    df,
    result_col = ".boxcox_transform"
  )

  expect_equal(result$n_used, 3)
  expect_equal(result$n_detect, 3)
})

test_that("guidance thresholds affect classifications", {
  default <- statistical_decision(
    percent_censored = 12,
    n_used = 25,
    n_detect = 22,
    profile = guidance_profile("epa_unified")
  )

  conservative <- statistical_decision(
    percent_censored = 12,
    n_used = 25,
    n_detect = 22,
    profile = guidance_profile("conservative")
  )

  expect_equal(
    default$censoring_class,
    "low_censoring"
  )

  expect_equal(
    conservative$censoring_class,
    "moderate_censoring"
  )
})

test_that("method overrides preserve guidance recommendations", {
  df <- tibble::tibble(
    analysis_result = seq_len(20),
    censored = rep(FALSE, 20),
    comparison_group = rep(
      c("A", "B"),
      each = 10
    )
  )

  plan <- analysis_plan(
    objective = "comparison",
    response = "analysis_result",
    censored = "censored",
    comparison = "comparison_group",
    method = "welch"
  )

  selection <- select_statistical_method(
    data = df,
    plan = plan
  )

  expect_equal(
    selection$recommended_method,
    "anova"
  )

  expect_equal(
    selection$selected_method,
    "welch"
  )

  expect_equal(
    selection$method,
    "welch"
  )

  expect_true(
    selection$override_applied
  )

  expect_equal(
    selection$selection_source,
    "analysis_plan"
  )

  expect_equal(
    selection$guidance_basis,
    "low_censoring"
  )
})

test_that("method overrides can be disabled", {
  df <- tibble::tibble(
    analysis_result = seq_len(20),
    censored = rep(FALSE, 20),
    comparison_group = rep(
      c("A", "B"),
      each = 10
    )
  )

  plan <- analysis_plan(
    objective = "comparison",
    response = "analysis_result",
    censored = "censored",
    comparison = "comparison_group",
    method = "welch"
  )

  expect_error(
    select_statistical_method(
      data = df,
      plan = plan,
      allow_override = FALSE
    ),
    "overrides are disabled"
  )
})
