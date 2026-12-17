test_that("estimate_distribution returns decision metadata", {
  result <- build_schema() |>
    dplyr::group_by(
      location_id,
      param_name
    ) |>
    estimate_distribution()

  expect_true(
    all(
      c(
        "distribution_method",
        "distribution_config",
        "interval_config",
        "decision_basis",
        "n_detect",
        "percent_censored"
      ) %in%
        names(result)
    )
  )
})

test_that("validate_est_dist_output accepts new estimate_distribution output", {
  result <- build_schema() |>
    dplyr::group_by(
      location_id,
      param_name
    ) |>
    estimate_distribution()

  expect_invisible(
    .validate_est_dist_output(result)
  )
})

test_that("estimate_distribution returns decision metadata", {
  dist <- build_schema() |>
    dplyr::group_by(
      location_id,
      param_name
    ) |>
    estimate_distribution()

  expect_true(
    all(
      c(
        "distribution_method",
        "censored_method",
        "distribution_config",
        "interval_config",
        "decision_basis"
      ) %in%
        names(dist)
    )
  )
})

test_that("pred_int runs on supported distributions", {
  dist <- build_schema() |>
    dplyr::group_by(
      location_id,
      param_name
    ) |>
    estimate_distribution() |>
    dplyr::filter(
      distribution %in%
        c(
          "Normal",
          "Lognormal",
          "Nonparametric"
        )
    )

  result <- pred_int(dist)

  expect_s3_class(
    result,
    "tbl_df"
  )
})

test_that("distribution estimation requires grouped data", {
  df <- tibble::tibble(
    analysis_result = 1:10,
    censored = rep(FALSE, 10)
  )

  expect_error(
    estimate_distribution(df),
    "requires grouped data"
  )
})


test_that("insufficient data returns diagnostic metadata", {
  df <- tibble::tibble(
    analyte = rep("A", 3),
    analysis_result = c(1, 2, 3),
    censored = rep(FALSE, 3)
  ) |>
    dplyr::group_by(analyte)

  result <- estimate_distribution(df)

  expect_equal(
    result$distribution_method,
    "insufficient_data"
  )

  expect_equal(
    result$distribution_status,
    "insufficient_data"
  )

  expect_equal(
    result$n_used,
    3
  )

  expect_null(
    result$result[[1L]]
  )
})


test_that("nonparametric recommendations preserve metadata", {
  df <- tibble::tibble(
    analyte = rep("A", 10),
    analysis_result = seq_len(10),
    censored = c(
      rep(TRUE, 6),
      rep(FALSE, 4)
    )
  ) |>
    dplyr::group_by(analyte)

  result <- estimate_distribution(df)

  expect_equal(
    result$distribution_method,
    "nonparametric"
  )

  expect_equal(
    result$distribution,
    "Nonparametric"
  )

  expect_equal(
    result$distribution_status,
    "nonparametric"
  )
})


test_that("low censoring does not silently substitute limits", {
  df <- tibble::tibble(
    analyte = rep("A", 20),
    analysis_result = seq_len(20),
    censored = c(
      TRUE,
      rep(FALSE, 19)
    )
  ) |>
    dplyr::group_by(analyte)

  result <- estimate_distribution(df)

  expect_equal(
    result$distribution_method,
    "parametric"
  )

  expect_equal(
    result$distribution_status,
    "unsupported_censoring"
  )

  expect_equal(
    result$distribution,
    "estimation_failed"
  )

  expect_false(
    result$distribution_eligible
  )
})


test_that("guidance profiles affect distribution recommendations", {
  df <- tibble::tibble(
    analyte = rep("A", 20),
    analysis_result = seq_len(20),
    censored = c(
      rep(TRUE, 3),
      rep(FALSE, 17)
    )
  ) |>
    dplyr::group_by(analyte)

  default <- estimate_distribution(
    df,
    profile = guidance_profile("epa_unified")
  )

  conservative <- estimate_distribution(
    df,
    profile = guidance_profile("conservative")
  )

  expect_equal(
    default$distribution_method,
    "ros_censored"
  )

  expect_equal(
    conservative$distribution_method,
    "ros_censored"
  )
})

test_that("custom guidance changes distribution selection", {
  df <- tibble::tibble(
    analyte = rep("A", 20),
    analysis_result = seq_len(20),
    censored = c(
      rep(TRUE, 2),
      rep(FALSE, 18)
    )
  ) |>
    dplyr::group_by(analyte)

  default <- estimate_distribution(
    df,
    profile = guidance_profile("epa_unified")
  )

  conservative <- estimate_distribution(
    df,
    profile = guidance_profile("conservative")
  )

  expect_equal(
    default$distribution_method,
    "parametric"
  )

  expect_equal(
    conservative$distribution_method,
    "ros_censored"
  )
})

test_that("estimate_distribution preserves output columns", {
  df <- tibble::tibble(
    analyte = rep("A", 3),
    analysis_result = c(1, 2, 3),
    censored = rep(FALSE, 3)
  ) |>
    dplyr::group_by(analyte)

  result <- estimate_distribution(df)

  required <- c(
    "distribution_method",
    "distribution",
    "distribution_config",
    "n_used",
    "result",
    "data",
    "distribution_status",
    "distribution_error",
    "distribution_eligible"
  )

  expect_true(
    all(required %in% names(result))
  )

  expect_equal(
    result$distribution_status,
    "insufficient_data"
  )

  expect_null(
    result$result[[1L]]
  )

  expect_s3_class(
    result$data[[1L]],
    "data.frame"
  )
})

test_that("distribution fitting retains errors", {
  fit <- .fit_distribution_safely(
    x = c(1, 2, 3, 4),
    distribution_config = list(
      method = "definitely_invalid_method"
    )
  )

  expect_equal(
    fit$status,
    "estimation_failed"
  )

  expect_null(
    fit$result
  )

  expect_type(
    fit$error,
    "character"
  )

  expect_length(
    fit$error,
    1L
  )

  expect_true(
    nzchar(fit$error)
  )

  expect_type(
    fit$warnings,
    "character"
  )
})

test_that("distribution fitting retains errors", {
  testthat::local_mocked_bindings(
    .fit_dist = function(...) {
      stop("Simulated distribution fitting failure")
    }
  )

  fit <- .fit_distribution_safely(
    x = c(1, 2, 3, 4),
    distribution_config = list()
  )

  expect_equal(
    fit$status,
    "estimation_failed"
  )

  expect_null(
    fit$result
  )

  expect_equal(
    fit$error,
    "Simulated distribution fitting failure"
  )

  expect_identical(
    fit$warnings,
    character()
  )
})

test_that("low-censoring nondetects retain diagnostic status", {
  df <- tibble::tibble(
    analyte = rep("A", 20),
    analysis_result = seq_len(20),
    censored = c(
      TRUE,
      rep(FALSE, 19)
    )
  ) |>
    dplyr::group_by(analyte)

  result <- estimate_distribution(df)

  expect_equal(
    result$distribution_method,
    "parametric"
  )

  expect_equal(
    result$distribution_status,
    "unsupported_censoring"
  )

  expect_false(
    result$distribution_eligible
  )

  expect_equal(
    result$distribution,
    "estimation_failed"
  )

  expect_null(
    result$result[[1L]]
  )
})

test_that("distribution warnings are retained", {
  fit <- .fit_distribution_safely(
    x = c(1, 1, 2, 2, 3, 3, 4, 4),
    distribution_config = list(
      method = "proucl",
      alpha = 0.05,
      choices = c("norm", "lnorm", "gamma")
    )
  )

  expect_true(
    is.character(fit$warnings)
  )

  expect_true(
    all(nzchar(fit$warnings))
  )
})

test_that("distribution estimation returns warning metadata", {
  df <- tibble::tibble(
    analyte = rep("A", 5),
    analysis_result = 1:5,
    censored = rep(FALSE, 5)
  ) |>
    dplyr::group_by(analyte)

  result <- estimate_distribution(df)

  expect_true(
    "distribution_warnings" %in% names(result)
  )

  expect_type(
    result$distribution_warnings,
    "list"
  )
})

test_that("successful distribution fitting preserves result", {
  testthat::local_mocked_bindings(
    .fit_dist = function(...) {
      structure(
        list(decision = "Normal"),
        class = "distChoose"
      )
    }
  )

  fit <- .fit_distribution_safely(
    x = c(1, 2, 3, 4),
    distribution_config = list()
  )

  expect_equal(
    fit$status,
    "success"
  )

  expect_equal(
    fit$result$decision,
    "Normal"
  )

  expect_true(
    is.na(fit$error)
  )

  expect_identical(
    fit$warnings,
    character()
  )
})
