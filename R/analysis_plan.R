#' Statistical Decision Guidance
#'
#' Selects recommended statistical methods based on sample size and
#' the degree of censoring.
#'
#' This function implements a rule-based statistical decision framework
#' for environmental monitoring data. Recommendations are based on:
#'
#' \itemize{
#'    \item number of usable observations
#'    \item number of detected observations
#'    \item percentage censored
#'}
#'
#' Returned guidance can be used to select:
#'
#' \itemize{
#'   \item distribution estimation methods
#'   \item trend analysis approaches
#'   \item censored-data handling methods
#'   \item interval estimation settings
#' }
#'
#' The default profile follows EPA-style guidance in which
#' parametric methods are preferred for low censoring, regression-on-order
#' statistics (ROS) is preferred for moderate censoring, and
#' nonparametric methods are preferred when censoring becomes extensive.
#'
#' @param percent_censored Numeric percentage of censored observations.
#' @param n_used Number of non-missing observations available for
#'   statistical evaluation.
#' @param n_detect Number of detected (non-censored) observations.
#' @param profile A guidance profile created by
#'   [guidance_profile()].
#'
#' @returns
#' A tibble with class `"statistical_decision"`.
#'
#' The returned object contains:
#'
#' \describe{
#'   \item{n_used}{
#'     Number of analytical results used in evaluation.
#'   }
#'
#'   \item{n_detect}{
#'     Number of uncensored observations.
#'   }
#'
#'   \item{percent_censored}{
#'     Percentage of observations classified as censored.
#'   }
#'
#'   \item{censoring_class}{
#'     Censoring category:
#'     `"low_censoring"`,
#'     `"moderate_censoring"`,
#'     `"high_censoring"`,
#'     `"extreme_censoring"`,
#'     or `"all_nondetect"`.
#'   }
#'
#'   \item{distribution_method}{
#'     Recommended distributional analysis approach.
#'   }
#'
#'   \item{trend_method}{
#'     Recommended trend evaluation method.
#'   }
#'
#'   \item{trend_guidance}{
#'     Recommended interpretation of trend results.
#'   }
#'
#'   \item{censored_method}{
#'     Recommended censored-data treatment method for trend analyses.
#'   }
#'
#'   \item{distribution_config}{
#'     Configuration list suitable for
#'     [estimate_distribution()].
#'   }
#'
#'   \item{interval_config}{
#'     Configuration list suitable for interval estimation
#'     functions.
#'   }
#'   \item{interval_method}{
#'     Recommended interval method.
#'   }
#'   \item{decision_basis}{
#'     Primary basis for the recommendation.
#'   }
#'   \item{comparison_method}{
#'     Recommended multiple-group comparison procedure.
#'   }
#' }
#'
#' @details
#' Distribution recommendations are assigned as follows:
#'
#' \tabular{lll}{
#' Condition \tab Recommendation \tab Method \cr
#' n_used < 4 \tab insufficient_data \tab no distribution fit \cr
#' low censoring \tab parametric \tab normal/lognormal evaluation \cr
#' moderate censoring \tab ros_censored \tab censored distribution fitting \cr
#' high censoring \tab nonparametric \tab nonparametric methods \cr
#' extreme censoring \tab descriptive_only \tab descriptive summaries only \cr
#' all nondetects \tab descriptive_only \tab descriptive summaries only
#' }
#'
#' Trend recommendations are based on Kendall-family methods.
#' Standard Mann-Kendall testing is recommended when sufficient
#' data are available. Screening-level interpretation may be
#' recommended for heavily censored datasets, and formal trend
#' testing is not recommended for datasets with complete
#' nondetection or insufficient observations.
#'
#' @seealso
#' [derive_decision()],
#' [estimate_distribution()],
#' [guidance_profile()],
#' [guidance_options()]
#'
#' @examples
#' statistical_decision(
#'   percent_censored = 10,
#'   n_used = 20,
#'   n_detect = 18
#' )
#'
#' statistical_decision(
#'   percent_censored = 75,
#'   n_used = 16,
#'   n_detect = 4
#' )
#'
#' statistical_decision(
#'   percent_censored = c(5, 25, 80),
#'   n_used = c(10, 10, 10),
#'   n_detect = c(9, 7, 2)
#' )
#'
#' @export
statistical_decision <- function(
  percent_censored,
  n_used,
  n_detect,
  profile = guidance_options(),
  validate_consistency = FALSE
) {
  .validate_guidance_profile(profile)

  .validate_decision_inputs(
    percent_censored = percent_censored,
    n_used = n_used,
    n_detect = n_detect,
    validate_consistency = validate_consistency
  )

  if (any(n_detect > n_used)) {
    rlang::abort("`n_detect` cannot exceed `n_used`.")
  }

  if (
    !is.numeric(percent_censored) ||
      any(
        !is.na(percent_censored) &
          (!is.finite(percent_censored) |
            percent_censored < 0 |
            percent_censored > 100)
      )
  ) {
    rlang::abort(
      "`percent_censored` must contain values between 0 and 100."
    )
  }

  lengths <- c(
    length(percent_censored),
    length(n_used),
    length(n_detect)
  )

  if (length(unique(lengths)) != 1L) {
    rlang::abort(
      "`percent_censored`, `n_used`, and `n_detect` must have equal lengths."
    )
  }

  censoring_class <- .classify_censoring(
    percent_censored = percent_censored,
    profile = profile
  )

  distribution_method <-
    .recommended_distribution_method(
      censoring_class = censoring_class,
      n_used = n_used
    )

  interval_method <-
    .recommended_interval_method(
      censoring_class = censoring_class,
      n_used = n_used
    )

  comparison_method <- .recommended_comparison_method(
    censoring_class = censoring_class,
    n_used = n_used,
    n_detect = n_detect
  )

  tibble::tibble(
    n_used = n_used,
    n_detect = n_detect,
    percent_censored = percent_censored,
    censoring_class = censoring_class,

    distribution_method = distribution_method,

    trend_method = .recommended_trend_method(
      censoring_class = censoring_class,
      n_used = n_used
    ),

    trend_guidance = .recommended_trend_guidance(
      censoring_class = censoring_class,
      n_used = n_used
    ),

    censored_method = dplyr::case_when(
      is.na(censoring_class) ~ NA_character_,

      censoring_class == "all_nondetect" ~
        "descriptive_only",

      censoring_class == "low_censoring" ~
        "standard",

      censoring_class == "moderate_censoring" ~
        "ros",

      censoring_class == "high_censoring" ~
        "nonparametric",

      censoring_class == "extreme_censoring" ~
        "descriptive_only"
    ),

    distribution_config = purrr::map(
      distribution_method,
      .recommended_distribution_config
    ),

    interval_config = purrr::map(
      interval_method,
      .recommended_interval_config
    ),

    interval_method = interval_method,

    comparison_method = comparison_method,

    decision_basis = dplyr::case_when(
      is.na(n_used) ~
        NA_character_,

      n_used == 0L ~
        "no_usable_observations",

      is.na(censoring_class) ~
        NA_character_,

      n_used < 4L ~
        "fewer_than_4_observations",

      censoring_class == "all_nondetect" ~
        "all_observations_censored",

      TRUE ~
        censoring_class
    )
  ) |>
    dplyr::relocate(
      n_used,
      n_detect,
      percent_censored,
      censoring_class,
      censored_method,
      decision_basis,
      distribution_method,
      distribution_config,
      comparison_method,
      interval_method,
      interval_config,
      trend_guidance,
      trend_method
    ) |>
    structure(
      class = c(
        "statistical_decision",
        "tbl_df",
        "tbl",
        "data.frame"
      )
    )
}

#' Derive Statistical Decision Guidance from Data
#'
#' Calculates censoring metrics directly from analytical results and returns
#' statistical guidance generated by [statistical_decision()].
#'
#' This function computes:
#'
#' \itemize{
#'   \item number of usable observations (`n_used`)
#'   \item number of detected observations (`n_detect`)
#'   \item percentage of censored observations (`percent_censored`)
#' }
#'
#' These metrics are then evaluated using
#' [statistical_decision()] to classify the degree of censoring and
#' recommend appropriate statistical methods for:
#'
#' \itemize{
#'   \item distribution estimation
#'   \item trend analysis
#'   \item multiple-group comparison
#'   \item interval estimation
#'   \item censored-data treatment
#' }
#'
#' Missing analytical results or missing censoring indicators are excluded
#' from the calculation of censoring metrics.
#'
#' @param df A data frame, grouped data frame, or `env_schema` object
#'   containing analytical results.
#'
#' @param result_col Optional name of the numeric analytical result column.
#'   If `NULL`, the column is resolved automatically.
#'
#'   For ordinary data frames, the default is `"analysis_result"`.
#'
#'   For `env_schema` objects, the active analysis result variable returned by
#'   [analysis_result_var()] is used.
#'
#' @param censored_col Optional name of the logical censoring indicator
#'   column. `TRUE` indicates a censored observation and `FALSE`
#'   indicates a detected observation.
#'
#'   If `NULL`, the column is resolved automatically.
#'
#'   For ordinary data frames, the default is `"censored"`.
#'
#'   For `env_schema` objects, the active censoring variable returned by
#'   [censored_var()] is used.
#'
#' @param ... Additional arguments passed to S3 methods.
#'
#' @returns
#'
#' ## Ungrouped input
#'
#' For ordinary data frames and `env_schema` objects,
#' a one-row tibble with class `"statistical_decision"`.
#'
#' See [statistical_decision()] for a complete description of the
#' returned columns.
#'
#' ## Grouped input
#'
#' For grouped data frames, calculations are performed independently
#' within each group and the results are returned as a grouped tibble.
#'
#' Grouping variables are preserved in the output and each row
#' represents the recommended statistical guidance for a single group.
#'
#' @details
#'
#' A row contributes to the analysis only when both the result value
#' and censoring indicator are present.
#'
#' The number of usable observations is computed as:
#'
#' \deqn{
#' n_{used} =
#' \sum I(
#'   \mathrm{result\ not\ missing}
#'   \land
#'   \mathrm{censoring\ indicator\ not\ missing}
#' )
#' }
#'
#' The number of detects is computed as:
#'
#' \deqn{
#' n_{detect} =
#' \sum I(
#'   \mathrm{usable}
#'   \land
#'   \mathrm{not\ censored}
#' )
#' }
#'
#' The percentage censored is:
#'
#' \deqn{
#' 100 \times
#' \frac{\mathrm{number\ censored}}
#'      {\mathrm{number\ usable}}
#' }
#'
#' These values are supplied to [statistical_decision()] to generate
#' statistical recommendations.
#'
#' @section env_schema Method:
#'
#' When `df` inherits from `"env_schema"`, the active analytical result
#' and censoring variables are used automatically when
#' `result_col = NULL` and `censored_col = NULL`.
#'
#' This allows decision guidance to be derived consistently after
#' transformations such as:
#'
#' \itemize{
#'   \item changing the active result variable
#'   \item applying Box-Cox transformations
#'   \item creating derived analytical result columns
#' }
#'
#' @section Grouped Data:
#'
#' Grouped data frames are processed independently within each group
#' using [dplyr::group_modify()].
#'
#' This is useful for generating separate statistical recommendations
#' for analytes, locations, wells, sample types, seasons, or other
#' analytical strata:
#'
#' \preformatted{
#' groundwater |>
#'   dplyr::group_by(analyte) |>
#'   derive_decision()
#' }
#'
#' @seealso
#'
#' [statistical_decision()],
#' [guidance_profile()],
#' [guidance_options()],
#' [estimate_distribution()],
#' [analysis_result_var()],
#' [censored_var()]
#'
#' @examples
#'
#' df <- data.frame(
#'   analysis_result = c(
#'     5.2,
#'     4.8,
#'     5.6,
#'     0.5,
#'     0.5
#'   ),
#'   censored = c(
#'     FALSE,
#'     FALSE,
#'     FALSE,
#'     TRUE,
#'     TRUE
#'   )
#' )
#'
#' derive_decision(df)
#'
#' df |>
#'   dplyr::mutate(
#'     analyte = c(
#'       "Arsenic",
#'       "Arsenic",
#'       "Arsenic",
#'       "Lead",
#'       "Lead"
#'     )
#'   ) |>
#'   dplyr::group_by(analyte) |>
#'   derive_decision()
#'
#' @export
derive_decision <- function(df, ...) {
  UseMethod("derive_decision")
}

#' @rdname derive_decision
#' @export
derive_decision.data.frame <- function(
  df,
  result_col = NULL,
  censored_col = NULL,
  profile = guidance_options(),
  ...
) {
  columns <- .resolve_analysis_columns(
    df,
    result_col,
    censored_col
  )

  .derive_decision_core(
    df = df,
    result_col = columns$result_col,
    censored_col = columns$censored_col,
    profile = profile
  )
}

#' @rdname derive_decision
#' @export
derive_decision.grouped_df <- function(
  df,
  result_col = NULL,
  censored_col = NULL,
  profile = guidance_options(),
  ...
) {
  .derive_decision_grouped(
    df = df,
    result_col = result_col,
    censored_col = censored_col,
    profile = profile
  )
}

#' @rdname derive_decision
#' @export
derive_decision.env_schema <- function(
  df,
  result_col = NULL,
  censored_col = NULL,
  profile = guidance_options(),
  ...
) {
  if (dplyr::is_grouped_df(df)) {
    return(
      .derive_decision_grouped(
        df = df,
        result_col = result_col,
        censored_col = censored_col,
        profile = profile
      )
    )
  }

  columns <- .resolve_analysis_columns(
    df,
    result_col,
    censored_col
  )

  .derive_decision_core(
    df = df,
    result_col = columns$result_col,
    censored_col = columns$censored_col,
    profile = profile
  )
}

#' @rdname derive_decision
#' @export
derive_decision.grouped_env_schema <- function(
  df,
  result_col = NULL,
  censored_col = NULL,
  profile = guidance_options(),
  ...
) {
  .derive_decision_grouped(
    df = df,
    result_col = result_col,
    censored_col = censored_col,
    profile = profile
  )
}

#' @keywords internal
.derive_decision_grouped <- function(
  df,
  result_col = NULL,
  censored_col = NULL,
  profile = guidance_options()
) {
  columns <- .resolve_analysis_columns(
    df = df,
    result_col = result_col,
    censored_col = censored_col
  )

  dplyr::group_modify(
    df,
    ~ .derive_decision_core(
      df = .x,
      result_col = columns$result_col,
      censored_col = columns$censored_col,
      profile = profile
    )
  )
}

#' @keywords internal
.derive_decision_core <- function(
  df,
  result_col,
  censored_col,
  profile = guidance_options()
) {
  columns <- .resolve_analysis_columns(
    df = df,
    result_col = result_col,
    censored_col = censored_col
  )

  metrics <- .compute_decision_metrics(
    df = df,
    result_col = columns$result_col,
    censored_col = columns$censored_col
  )

  statistical_decision(
    percent_censored = metrics$percent_censored,
    n_used = metrics$n_used,
    n_detect = metrics$n_detect,
    profile = profile,
    validate_consistency = TRUE
  )
}

#' Print Statistical Decision Object
#'
#' Prints a compact summary of a
#' `"statistical_decision"` object.
#'
#' @param x A `"statistical_decision"` object.
#' @param ... Unused.
#'
#' @returns
#' The input object, invisibly.
#'
#' @examples
#' decision <- statistical_decision(
#'   percent_censored = 25,
#'   n_used = 12,
#'   n_detect = 9
#' )
#'
#' print(decision)
#'
#' @export
print.statistical_decision <- function(
  x,
  ...
) {
  cat(
    "<statistical_decision>\n"
  )

  print(
    tibble::as_tibble(x)
  )

  invisible(x)
}

#' Guidance Options
#'
#' Retrieves the active statistical guidance options used to classify
#' censoring severity and select recommended analytical methods.
#'
#' Guidance options are read from the global package option
#' `"manager.guidance"`. If no option has been set, EPA-style default
#' thresholds are returned.
#'
#' These thresholds are used by [statistical_decision()] to classify
#' censoring as low, moderate, high, or extreme and to determine
#' recommended distribution fitting, trend analysis, and censored-data
#' handling approaches.
#'
#' @returns
#' A named list containing:
#'
#' \describe{
#'   \item{low_threshold}{
#'     Threshold separating low and moderate censoring.
#'   }
#'
#'   \item{moderate_threshold}{
#'     Threshold separating moderate and high censoring.
#'   }
#'
#'   \item{high_threshold}{
#'     Threshold separating high and extreme censoring.
#'   }
#' }
#'
#' @details
#' The default values are:
#'
#' \itemize{
#'   \item `low_threshold = 15`
#'   \item `moderate_threshold = 50`
#'   \item `high_threshold = 90`
#' }
#'
#' These defaults correspond to the thresholds used by the
#' `"epa_unified"` [guidance_profile()].
#'
#' Users may override the defaults using [options()]:
#'
#' \preformatted{
#' options(
#'   manager.guidance = list(
#'     low_threshold = 10,
#'     moderate_threshold = 25,
#'     high_threshold = 75
#'   )
#' )
#' }
#'
#' @examples
#' guidance_options()
#'
#' options(
#'   manager.guidance = list(
#'     low_threshold = 10,
#'     moderate_threshold = 25,
#'     high_threshold = 75
#'   )
#' )
#'
#' guidance_options()
#'
#' @seealso
#' [guidance_profile()],
#' [statistical_decision()]
#'
#' @export
guidance_options <- function() {
  getOption(
    "manager.guidance",
    guidance_profile("epa_unified")
  )
}

#' Guidance Profiles
#'
#' Returns predefined statistical decision thresholds used by
#' [statistical_decision()].
#'
#' Guidance profiles control the censoring levels used to distinguish
#' between low, moderate, high, and extreme censoring conditions.
#'
#' @param profile Character value specifying the profile.
#' One of:
#'
#' \itemize{
#'   \item `"epa_unified"`
#'   \item `"conservative"`
#'   \item `"site_specific"`
#' }
#'
#' @returns
#' A named list containing:
#'
#' \describe{
#'   \item{low_threshold}{
#'     Boundary between low and moderate censoring.
#'   }
#'
#'   \item{moderate_threshold}{
#'     Boundary between moderate and high censoring.
#'   }
#'
#'   \item{high_threshold}{
#'     Boundary between high and extreme censoring.
#'   }
#' }
#'
#' @details
#' The built-in profiles are:
#'
#' \describe{
#'   \item{epa_unified}{
#'     15%, 50%, 90%
#'   }
#'
#'   \item{conservative}{
#'     10%, 25%, 75%
#'   }
#'
#'   \item{site_specific}{
#'     20%, 60%, 90%
#'   }
#' }
#'
#' These profiles influence recommended distribution fitting,
#' trend interpretation, and censored-data handling methods.
#'
#' @seealso
#' [guidance_options()],
#' [statistical_decision()]
#'
#' @examples
#' guidance_profile()
#'
#' guidance_profile("conservative")
#'
#' @export
guidance_profile <- function(
  profile = c(
    "epa_unified",
    "conservative",
    "site_specific"
  )
) {
  profile <- match.arg(profile)

  switch(
    profile,

    epa_unified = list(
      low_threshold = 15,
      moderate_threshold = 50,
      high_threshold = 90
    ),

    conservative = list(
      low_threshold = 10,
      moderate_threshold = 25,
      high_threshold = 75
    ),

    site_specific = list(
      low_threshold = 20,
      moderate_threshold = 60,
      high_threshold = 90
    )
  )
}


#' Create a statistical analysis plan
#'
#' @param objective Analysis objective:
#'   "distribution", "trend", "comparison", "interval", or "control_chart".
#' @param response Name of the numeric response column.
#' @param censored Name of the logical censoring-indicator column.
#' @param date Optional date/time column used for trend analyses.
#' @param group Optional grouping column.
#' @param comparison Optional comparison column.
#' @param method Optional pre-specified method. If NULL, the method is selected
#'   using the guidance rules.
#' @param alpha Type I error rate.
#' @param confidence_level Confidence level for intervals.
#' @param censoring_method Explicit censored-data method, if required.
#' @param missing_policy Missing-data policy.
#' @param guidance Guidance profile returned by guidance_profile().
#' @param parameters Additional method-specific parameters.
#'
#' @return An object of class "statistical_analysis_plan".
#' @export
analysis_plan <- function(
  objective = c(
    "distribution",
    "trend",
    "comparison",
    "interval",
    "control_chart"
  ),
  response = NULL,
  censored = NULL,
  date = NULL,
  group = NULL,
  comparison = NULL,
  method = NULL,
  alpha = 0.05,
  confidence_level = 0.95,
  censoring_method = NULL,
  missing_policy = c("exclude_required_fields", "error"),
  guidance = guidance_options(),
  parameters = list()
) {
  objective <- match.arg(objective)
  missing_policy <- match.arg(missing_policy)

  plan <- list(
    objective = objective,
    response = response,
    censored = censored,
    date = date,
    group = group,
    comparison = comparison,
    method = method,
    alpha = alpha,
    confidence_level = confidence_level,
    censoring_method = censoring_method,
    missing_policy = missing_policy,
    guidance = guidance,
    parameters = parameters
  )

  class(plan) <- "statistical_analysis_plan"
  validate_analysis_plan(plan)

  plan
}


#' Validate a statistical analysis plan
#'
#' @param plan A statistical_analysis_plan object or compatible list.
#'
#' @return Invisibly returns TRUE.
#' @export
validate_analysis_plan <- function(plan) {
  if (!is.list(plan)) {
    rlang::abort("`plan` must be a list.")
  }

  .validate_guidance_profile(plan$guidance)

  required <- c(
    "objective",
    "response",
    "censored",
    "date",
    "group",
    "comparison",
    "method",
    "alpha",
    "confidence_level",
    "censoring_method",
    "missing_policy",
    "guidance",
    "parameters"
  )

  missing_fields <- setdiff(required, names(plan))

  if (length(missing_fields) > 0L) {
    rlang::abort(
      paste(
        "The analysis plan is missing:",
        paste(missing_fields, collapse = ", ")
      )
    )
  }

  valid_objectives <- c(
    "distribution",
    "trend",
    "comparison",
    "interval",
    "control_chart"
  )

  if (
    !is.character(plan$objective) ||
      length(plan$objective) != 1L ||
      !plan$objective %in% valid_objectives
  ) {
    rlang::abort(
      paste(
        "`objective` must be one of:",
        paste(valid_objectives, collapse = ", ")
      )
    )
  }

  if (
    !is.character(plan$response) ||
      length(plan$response) != 1L ||
      is.na(plan$response)
  ) {
    rlang::abort("`response` must be one column name.")
  }

  if (
    !is.numeric(plan$alpha) ||
      length(plan$alpha) != 1L ||
      is.na(plan$alpha) ||
      plan$alpha <= 0 ||
      plan$alpha >= 1
  ) {
    rlang::abort("`alpha` must be a single number between 0 and 1.")
  }

  if (
    !is.numeric(plan$confidence_level) ||
      length(plan$confidence_level) != 1L ||
      is.na(plan$confidence_level) ||
      plan$confidence_level <= 0 ||
      plan$confidence_level >= 1
  ) {
    rlang::abort(
      "`confidence_level` must be a single number between 0 and 1."
    )
  }

  if (!is.list(plan$guidance)) {
    rlang::abort("`guidance` must be a guidance profile list.")
  }

  required_guidance <- c(
    "low_threshold",
    "moderate_threshold",
    "high_threshold"
  )

  if (!all(required_guidance %in% names(plan$guidance))) {
    rlang::abort(
      paste(
        "`guidance` must contain:",
        paste(required_guidance, collapse = ", ")
      )
    )
  }

  thresholds <- unlist(plan$guidance[required_guidance], use.names = FALSE)

  if (
    !is.numeric(thresholds) ||
      anyNA(thresholds) ||
      any(thresholds < 0 | thresholds > 100) ||
      is.unsorted(thresholds, strictly = TRUE)
  ) {
    rlang::abort(
      "Guidance thresholds must be strictly increasing percentages from 0 to 100."
    )
  }

  if (plan$objective == "trend" && is.null(plan$date)) {
    rlang::abort("Trend analyses require `date`.")
  }

  if (plan$objective == "comparison" && is.null(plan$comparison)) {
    rlang::abort("Comparison analyses require `comparison`.")
  }

  if (
    plan$objective == "control_chart" &&
      is.null(plan$group) &&
      is.null(plan$date)
  ) {
    rlang::abort(
      "Control-chart analyses require either `group` or `date`."
    )
  }

  invisible(TRUE)
}


#' Validate data against an analysis plan
#'
#' @param data A data frame or env_schema object.
#' @param plan A statistical_analysis_plan object.
#'
#' @return A validated data frame.
#' @export
validate_analysis_data <- function(data, plan) {
  validate_analysis_plan(plan)

  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data frame or env_schema object.")
  }

  response_col <- plan$response

  if (
    inherits(data, "env_schema") &&
      identical(response_col, ".analysis_result")
  ) {
    response_col <- analysis_result_var(data)
  }

  censored_col <- plan$censored

  if (
    inherits(data, "env_schema") &&
      identical(censored_col, ".censored")
  ) {
    censored_col <- censored_var(data)
  }

  required <- Filter(
    Negate(is.null),
    list(
      response_col,
      censored_col,
      plan$date,
      plan$group,
      plan$comparison
    )
  ) |>
    unlist(use.names = FALSE) |>
    unique()

  missing_columns <- setdiff(required, names(data))

  if (length(missing_columns) > 0L) {
    rlang::abort(
      paste(
        "Required columns are missing:",
        paste(missing_columns, collapse = ", ")
      )
    )
  }

  if (!is.numeric(data[[response_col]])) {
    rlang::abort(
      sprintf("`%s` must be numeric.", response_col)
    )
  }

  if (!is.logical(data[[censored_col]])) {
    rlang::abort(
      sprintf("`%s` must be logical.", censored_col)
    )
  }

  if (
    any(
      data[[response_col]][!is.na(data[[response_col]])] < 0,
      na.rm = TRUE
    )
  ) {
    rlang::abort("Negative analytical results are not permitted.")
  }

  data
}

#' Select a Statistical Method
#'
#' Selects a statistical method using the active
#' analysis plan and statistical decision guidance.
#'
#' The recommended method is preserved when an
#' explicit analyst override is supplied.
#'
#' @param data Analysis data.
#' @param plan Statistical analysis plan.
#' @param allow_override Whether explicit method
#'   overrides are permitted.
#'
#' @return A list containing method-selection
#'   metadata, decision metrics, and configuration.
#'
#' @export
select_statistical_method <- function(
  data,
  plan,
  allow_override = TRUE
) {
  validate_analysis_plan(plan)

  data <- validate_analysis_data(
    data,
    plan
  )

  columns <- .resolve_analysis_columns(
    df = data,
    result_col = if (
      inherits(data, "env_schema") &&
        identical(plan$response, ".analysis_result")
    ) {
      analysis_result_var(data)
    } else {
      plan$response
    },
    censored_col = if (
      inherits(data, "env_schema") &&
        identical(plan$censored, ".censored")
    ) {
      censored_var(data)
    } else {
      plan$censored
    }
  )

  metrics <- .compute_decision_metrics(
    df = data,
    result_col = columns$result_col,
    censored_col = columns$censored_col
  )

  decision <- statistical_decision(
    percent_censored = metrics$percent_censored,
    n_used = metrics$n_used,
    n_detect = metrics$n_detect,
    profile = plan$guidance,
    validate_consistency = TRUE
  )

  recommended_method <- .recommended_method(
    objective = plan$objective,
    decision = decision,
    plan = plan
  )

  override_applied <- !is.null(
    plan$method
  )

  if (
    override_applied &&
      !isTRUE(allow_override)
  ) {
    rlang::abort(
      paste(
        "An explicit method was supplied,",
        "but method overrides are disabled."
      )
    )
  }

  selected_method <- if (override_applied) {
    plan$method
  } else {
    recommended_method
  }

  selection_source <- if (override_applied) {
    "analysis_plan"
  } else {
    "statistical_guidance"
  }

  decision_basis <- if (override_applied) {
    "pre_specified_in_analysis_plan"
  } else {
    decision$decision_basis[[1L]]
  }

  eligibility <- .evaluate_method_eligibility(
    method = selected_method,
    metrics = metrics
  )

  list(
    method = selected_method,

    recommended_method = recommended_method,
    selected_method = selected_method,

    selection_source = selection_source,
    override_applied = override_applied,

    objective = plan$objective,

    censoring_class = decision$censoring_class[[1L]],

    n_used = metrics$n_used,
    n_detect = metrics$n_detect,
    n_censored = metrics$n_censored,
    percent_censored = metrics$percent_censored,

    decision_basis = decision_basis,

    guidance_basis = decision$decision_basis[[1L]],

    comparison_method = decision$comparison_method[[1L]],

    distribution_config = decision$distribution_config[[1L]],

    interval_config = decision$interval_config[[1L]],

    result_col = columns$result_col,
    censored_col = columns$censored_col,

    alpha = plan$alpha,
    confidence_level = plan$confidence_level,

    guidance = plan$guidance,
    parameters = plan$parameters,

    eligibility = eligibility,
    eligible = eligibility$eligible,
    eligibility_reasons = eligibility$reasons
  )
}

#' @keywords internal
.recommended_method <- function(
  objective,
  decision,
  plan
) {
  censoring_class <- decision$censoring_class[[1]]

  switch(
    objective,

    distribution = switch(
      decision$distribution_method[[1]],
      parametric = "parametric_distribution",
      ros_censored = "ros_censored_distribution",
      nonparametric = "nonparametric_distribution",
      descriptive_only = "descriptive_only",
      insufficient_data = "descriptive_only"
    ),

    trend = switch(
      decision$trend_method[[1]],
      insufficient_data = "descriptive_only",
      mann_kendall = "mann_kendall",
      censored_kendall = "censored_kendall",
      screening_only = "trend_screening_only"
    ),

    comparison = decision$comparison_method[[1]],

    interval = switch(
      decision$interval_method[[1]],
      parametric = "parametric_prediction_interval",
      ros_censored = "ros_prediction_interval",
      nonparametric = "nonparametric_prediction_interval",
      descriptive_only = "descriptive_only",
      insufficient_data = "descriptive_only"
    ),

    control_chart = if (censoring_class == "low_censoring") {
      "parametric_control_chart"
    } else {
      "unsupported_control_chart"
    }
  )
}


#' Run an analysis from an analysis plan
#'
#' Method execution is intentionally delegated to handler functions. This
#' prevents run_analysis() from silently substituting a different statistical
#' method when the requested method is unavailable or assumptions fail.
#'
#' @param data Analysis data.
#' @param plan A statistical_analysis_plan object.
#' @param handlers Named list of analysis handler functions. Each handler must
#'   accept `data`, `plan`, and `selection`.
#' @param allow_override Whether an explicit plan method may override guidance.
#'
#' @return An object of class "environmental_analysis_result".
#' @export
run_analysis <- function(
  data,
  plan,
  handlers = list(),
  allow_override = TRUE
) {
  started_at <- Sys.time()

  validate_analysis_plan(plan)
  data <- validate_analysis_data(data, plan)

  selection <- select_statistical_method(
    data = data,
    plan = plan,
    allow_override = allow_override
  )

  method <- selection$method
  handler <- handlers[[method]]

  if (!isTRUE(selection$eligible)) {
    rlang::abort(
      c(
        "The selected statistical method failed eligibility checks.",
        "i" = paste(
          selection$eligibility_reasons,
          collapse = "; "
        )
      )
    )
  }

  if (is.null(handler)) {
    rlang::abort(
      paste0(
        "No execution handler is registered for method `",
        method,
        "`. ",
        "Register it in `handlers` or specify a supported method."
      )
    )
  }

  if (!is.function(handler)) {
    rlang::abort(
      sprintf("Handler for method `%s` must be a function.", method)
    )
  }

  result <- handler(
    data = data,
    plan = plan,
    selection = selection
  )

  structure(
    list(
      result = result,
      selection = selection,
      plan = plan,
      n_input = nrow(data),
      started_at = started_at,
      completed_at = Sys.time(),
      provenance = list(
        r_version = R.version.string,
        packages = utils::sessionInfo()$otherPkgs
      )
    ),
    class = "environmental_analysis_result"
  )
}


#' Print an environmental analysis result
#'
#' @export
print.environmental_analysis_result <- function(x, ...) {
  cat("<environmental_analysis_result>\n")
  cat("Objective: ", x$selection$objective, "\n", sep = "")
  cat("Method: ", x$selection$method, "\n", sep = "")
  cat("Observations used: ", x$selection$n_used, "\n", sep = "")
  cat(
    "Censored: ",
    sprintf("%.1f%%", x$selection$percent_censored),
    "\n",
    sep = ""
  )
  cat("Decision basis: ", x$selection$decision_basis, "\n", sep = "")

  invisible(x)
}

#' @keywords internal
handle_distribution <- function(
  data,
  plan,
  selection
) {
  if (!exists("estimate_distribution", mode = "function")) {
    rlang::abort(
      "`estimate_distribution()` is required for distribution analyses."
    )
  }

  grouped <- data

  if (!dplyr::is_grouped_df(grouped)) {
    grouping_vars <- purrr::compact(
      c(plan$group, plan$comparison)
    )

    if (length(grouping_vars) == 0L) {
      rlang::abort(
        "Distribution analysis requires grouped data or a grouping variable."
      )
    }

    grouped <- dplyr::group_by(
      grouped,
      dplyr::across(dplyr::all_of(grouping_vars))
    )
  }

  estimate_distribution(
    grouped,
    distribution_config = selection$distribution_config %||%
      "auto",
    result_col = plan$response,
    censored_col = plan$censored
  )
}

#' @keywords internal
handle_descriptive_only <- function(
  data,
  plan,
  selection
) {
  values <- data[[plan$response]]
  usable <- !is.na(values)

  list(
    method = "descriptive_only",
    n = sum(usable),
    n_censored = sum(
      data[[plan$censored]][usable],
      na.rm = TRUE
    ),
    mean = if (sum(usable) > 0L) mean(values[usable]) else NA_real_,
    median = if (sum(usable) > 0L) median(values[usable]) else NA_real_,
    minimum = if (sum(usable) > 0L) min(values[usable]) else NA_real_,
    maximum = if (sum(usable) > 0L) max(values[usable]) else NA_real_
  )
}

#' @keywords internal
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

#' Internal helper: validate a guidance profile.
#' @keywords internal
.validate_guidance_profile <- function(profile) {
  required <- c(
    "low_threshold",
    "moderate_threshold",
    "high_threshold"
  )

  if (!is.list(profile) || !all(required %in% names(profile))) {
    rlang::abort(
      paste(
        "`profile` must contain:",
        paste(required, collapse = ", ")
      )
    )
  }

  thresholds <- unlist(profile[required], use.names = FALSE)

  if (
    !is.numeric(thresholds) ||
      length(thresholds) != 3L ||
      any(!is.finite(thresholds)) ||
      any(thresholds < 0 | thresholds > 100) ||
      any(diff(thresholds) <= 0)
  ) {
    rlang::abort(
      paste(
        "Guidance thresholds must be three",
        "finite, strictly increasing",
        "percentages between 0 and 100."
      )
    )
  }

  invisible(TRUE)
}


#' Internal helper: classify censoring percentages.
#'
#' Boundary behavior:
#'   [0, low_threshold)                 low_censoring
#'   [low_threshold, moderate_threshold) moderate_censoring
#'   [moderate_threshold, high_threshold) high_censoring
#'   [high_threshold, 100]              extreme_censoring
#'
#' Missing percentages remain NA.
#' @keywords internal
.classify_censoring <- function(
  percent_censored,
  profile = guidance_options()
) {
  .validate_guidance_profile(profile)

  if (!is.numeric(percent_censored)) {
    rlang::abort("`percent_censored` must be numeric.")
  }

  invalid <- !is.na(percent_censored) &
    (percent_censored < 0 | percent_censored > 100)

  if (any(invalid)) {
    rlang::abort(
      "`percent_censored` must contain percentages from 0 to 100."
    )
  }

  low <- profile$low_threshold
  moderate <- profile$moderate_threshold
  high <- profile$high_threshold

  dplyr::case_when(
    is.na(percent_censored) ~ NA_character_,
    percent_censored == 100 ~ "all_nondetect",
    percent_censored < low ~ "low_censoring",
    percent_censored < moderate ~ "moderate_censoring",
    percent_censored < high ~ "high_censoring",
    TRUE ~ "extreme_censoring"
  )
}

#' @keywords internal
.recommended_trend_method <- function(
  censoring_class,
  n_used
) {
  dplyr::case_when(
    is.na(n_used) ~
      NA_character_,

    n_used < 5L ~
      "insufficient_data",

    is.na(censoring_class) ~
      NA_character_,

    censoring_class == "all_nondetect" ~
      "insufficient_data",

    censoring_class == "low_censoring" ~
      "mann_kendall",

    censoring_class %in%
      c(
        "moderate_censoring",
        "high_censoring"
      ) ~
      "censored_kendall",

    censoring_class == "extreme_censoring" ~
      "screening_only"
  )
}

#' @keywords internal
.recommended_trend_guidance <- function(
  censoring_class,
  n_used
) {
  dplyr::case_when(
    is.na(n_used) ~
      NA_character_,

    n_used < 5L ~
      "insufficient_data",

    is.na(censoring_class) ~
      NA_character_,

    censoring_class == "all_nondetect" ~
      "insufficient_data",

    censoring_class %in%
      c(
        "low_censoring",
        "moderate_censoring",
        "high_censoring"
      ) ~
      "formal_trend_test",

    censoring_class == "extreme_censoring" ~
      "screening_only"
  )
}

#' @keywords internal
.recommended_distribution_method <- function(
  censoring_class,
  n_used
) {
  dplyr::case_when(
    is.na(n_used) ~ NA_character_,

    n_used < 4L ~
      "insufficient_data",

    is.na(censoring_class) ~ NA_character_,

    censoring_class == "all_nondetect" ~
      "descriptive_only",

    censoring_class == "low_censoring" ~
      "parametric",

    censoring_class == "moderate_censoring" ~
      "ros_censored",

    censoring_class == "high_censoring" ~
      "nonparametric",

    censoring_class == "extreme_censoring" ~
      "descriptive_only"
  )
}

#' @keywords internal
.recommended_distribution_config <- function(method) {
  config <- .default_distribution_config()

  config
}

#' @keywords internal
.default_distribution_config <- function() {
  list(
    parametric = list(
      method = "proucl",
      alpha = 0.05,
      choices = c(
        "norm",
        "lnorm",
        "gamma"
      )
    ),

    censored = list(
      method = "proucl",
      alpha = 0.05,
      choices = c(
        "norm",
        "lnorm",
        "gamma"
      ),
      censoring.side = "left"
    )
  )
}

#' @keywords internal
.recommended_interval_method <- function(
  censoring_class,
  n_used
) {
  dplyr::case_when(
    is.na(n_used) ~ NA_character_,

    n_used < 4L ~
      "insufficient_data",

    is.na(censoring_class) ~ NA_character_,

    censoring_class == "all_nondetect" ~
      "descriptive_only",

    censoring_class == "low_censoring" ~
      "parametric",

    censoring_class == "moderate_censoring" ~
      "ros_censored",

    censoring_class == "high_censoring" ~
      "nonparametric",

    censoring_class == "extreme_censoring" ~
      "descriptive_only"
  )
}

#' @keywords internal
.recommended_interval_config <- function(method) {
  switch(
    method,

    parametric = list(
      conf_level = 0.95,
      method = "Bonferroni",
      k = 1,
      n_mean = 1
    ),

    ros_censored = list(
      conf_level = 0.95,
      method = "Bonferroni",
      k = 1,
      n_mean = 1
    ),

    nonparametric = list(
      conf_level = 0.95,
      method = "Bonferroni",
      k = 1,
      n_mean = 1
    ),

    descriptive_only = list(),

    insufficient_data = list(),

    list()
  )
}

#' @keywords internal
.recommended_comparison_method <- function(
  censoring_class,
  n_used,
  n_detect
) {
  dplyr::case_when(
    is.na(n_used) ~ NA_character_,

    n_used < 4L ~
      "insufficient_data",

    is.na(censoring_class) ~ NA_character_,

    n_detect < 4L ~
      "insufficient_data",

    censoring_class %in%
      c(
        "all_nondetect",
        "extreme_censoring"
      ) ~
      "insufficient_data",

    censoring_class == "low_censoring" ~
      "anova",

    censoring_class %in%
      c(
        "moderate_censoring",
        "high_censoring"
      ) ~
      "censored_nonparametric",

    TRUE ~
      "insufficient_data"
  )
}

#' Compute statistical decision metrics
#'
#' @keywords internal
.compute_decision_metrics <- function(
  df,
  result_col,
  censored_col
) {
  required_cols <- c(
    result_col,
    censored_col
  )

  missing_cols <- setdiff(
    required_cols,
    names(df)
  )

  if (length(missing_cols) > 0L) {
    rlang::abort(
      paste(
        "Missing required columns:",
        paste(missing_cols, collapse = ", ")
      )
    )
  }

  results <- df[[result_col]]
  censored <- df[[censored_col]]

  if (!is.numeric(results)) {
    rlang::abort(
      sprintf(
        "`%s` must be numeric.",
        result_col
      )
    )
  }

  if (!is.logical(censored)) {
    rlang::abort(
      sprintf(
        "`%s` must be logical.",
        censored_col
      )
    )
  }

  usable <- is.finite(results) &
    !is.na(censored)

  n_used <- sum(usable)

  n_detect <- sum(
    !censored[usable]
  )

  n_censored <- sum(
    censored[usable]
  )

  percent_censored <- if (n_used == 0L) {
    NA_real_
  } else {
    100 * n_censored / n_used
  }

  list(
    n_used = n_used,
    n_detect = n_detect,
    n_censored = n_censored,
    percent_censored = percent_censored
  )
}

#' Validate statistical decision inputs
#'
#' @keywords internal
.validate_decision_inputs <- function(
  percent_censored,
  n_used,
  n_detect,
  validate_consistency = FALSE
) {
  .validate_count_vector(
    n_used,
    "n_used"
  )

  .validate_count_vector(
    n_detect,
    "n_detect"
  )

  lengths <- c(
    length(percent_censored),
    length(n_used),
    length(n_detect)
  )

  if (length(unique(lengths)) != 1L) {
    rlang::abort(
      paste(
        "`percent_censored`, `n_used`,",
        "and `n_detect` must have equal lengths."
      )
    )
  }

  if (
    !is.numeric(percent_censored) ||
      any(
        !is.na(percent_censored) &
          (!is.finite(percent_censored) |
            percent_censored < 0 |
            percent_censored > 100)
      )
  ) {
    rlang::abort(
      "`percent_censored` must contain values between 0 and 100."
    )
  }

  if (any(n_detect > n_used, na.rm = TRUE)) {
    rlang::abort(
      "`n_detect` cannot exceed `n_used`."
    )
  }

  if (
    !is.logical(validate_consistency) ||
      length(validate_consistency) != 1L ||
      is.na(validate_consistency)
  ) {
    rlang::abort(
      "`validate_consistency` must be TRUE or FALSE."
    )
  }

  zero_used <- !is.na(n_used) &
    n_used == 0L

  if (
    any(
      zero_used & !is.na(percent_censored)
    )
  ) {
    rlang::abort(
      "`percent_censored` must be NA when `n_used` is zero."
    )
  }

  if (
    any(
      zero_used &
        !is.na(n_detect) &
        n_detect != 0L
    )
  ) {
    rlang::abort(
      "`n_detect` must be zero when `n_used` is zero."
    )
  }

  if (isTRUE(validate_consistency)) {
    positive_used <- !is.na(n_used) &
      n_used > 0L

    incomplete <- positive_used &
      (is.na(n_detect) |
        is.na(percent_censored))

    if (any(incomplete)) {
      rlang::abort(
        paste(
          "Positive `n_used` requires",
          "non-missing `n_detect` and",
          "`percent_censored`."
        )
      )
    }

    complete <- positive_used &
      !is.na(n_detect) &
      !is.na(percent_censored)

    expected <- rep(
      NA_real_,
      length(n_used)
    )

    expected[complete] <-
      100 *
      (n_used[complete] -
        n_detect[complete]) /
      n_used[complete]

    inconsistent <- complete &
      abs(
        percent_censored - expected
      ) >
        1e-6

    if (any(inconsistent)) {
      rlang::abort(
        paste(
          "`percent_censored` is inconsistent",
          "with `n_used` and `n_detect`."
        )
      )
    }
  }

  invisible(TRUE)
}

#' Evaluate Statistical Method Eligibility
#'
#' @keywords internal
.evaluate_method_eligibility <- function(
  method,
  metrics
) {
  reasons <- character()

  if (is.na(method) || !nzchar(method)) {
    reasons <- c(
      reasons,
      "No statistical method was selected."
    )
  }

  if (metrics$n_used == 0L) {
    reasons <- c(
      reasons,
      "No usable observations are available."
    )
  }

  if (
    method %in%
      c(
        "parametric_distribution",
        "ros_censored_distribution",
        "nonparametric_distribution",
        "parametric_prediction_interval",
        "ros_prediction_interval",
        "nonparametric_prediction_interval"
      ) &&
      metrics$n_used < 4L
  ) {
    reasons <- c(
      reasons,
      "Fewer than four usable observations."
    )
  }

  if (
    method %in%
      c(
        "mann_kendall",
        "censored_kendall"
      ) &&
      metrics$n_used < 5L
  ) {
    reasons <- c(
      reasons,
      "Fewer than five usable observations."
    )
  }

  if (
    method %in%
      c(
        "anova",
        "welch",
        "kruskal"
      ) &&
      metrics$n_censored > 0L
  ) {
    reasons <- c(
      reasons,
      paste(
        "Ordinary comparison procedures",
        "do not account for censored observations."
      )
    )
  }

  list(
    eligible = length(reasons) == 0L,
    reasons = reasons,
    evaluated = c(
      "sample_size",
      "censoring"
    ),
    assumptions_verified = FALSE
  )
}
