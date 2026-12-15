# test-schoeller_plot.R

make_chemistry_df <- function(df) {
  schema <- env_schema(
    df,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit
  )

  .prepare_hydrochemical_schema(schema)
}

test_that(".transform_schoeller_data() returns expected Schoeller ions", {
  df <- tibble::tribble(
    ~location_id , ~sample_date          , ~param_name               , ~analysis_result , ~default_unit ,
    "MW-1"       , as.Date("2024-01-01") , "Calcium, dissolved"      ,               40 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Magnesium, dissolved"    ,               12 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Sodium, dissolved"       ,               20 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Potassium, dissolved"    ,                2 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Chloride, total"         ,               15 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Sulfate, total"          ,               30 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Alkalinity, total (lab)" ,              100 , "mg/L"
  )

  chemistry_df <- make_chemistry_df(df)

  result <- .transform_schoeller_data(
    chemistry_df
  )

  expect_setequal(
    levels(result$schoeller_axis),
    c(
      "Ca",
      "Mg",
      "Na + K",
      "Cl",
      "SO4",
      "Alk"
    )
  )

  expect_equal(
    nrow(result),
    6
  )
})

test_that("sodium and potassium are combined into Na + K", {
  df <- tibble::tribble(
    ~location_id , ~sample_date          , ~param_name            , ~analysis_result , ~default_unit ,
    "MW-1"       , as.Date("2024-01-01") , "Sodium, dissolved"    ,               20 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Potassium, dissolved" ,                5 , "mg/L"
  )

  chemistry_df <- make_chemistry_df(df)

  result <- .transform_schoeller_data(
    chemistry_df
  )

  expect_true(
    "Na + K" %in%
      unique(
        as.character(
          result$schoeller_axis
        )
      )
  )
})

test_that("missing potassium is handled gracefully", {
  df <- tibble::tribble(
    ~location_id , ~sample_date          , ~param_name            , ~analysis_result , ~default_unit ,
    "MW-1"       , as.Date("2024-01-01") , "Sodium, dissolved"    ,               20 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Calcium, dissolved"   ,               40 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Magnesium, dissolved" ,               10 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Chloride, total"      ,               20 , "mg/L"
  )

  chemistry_df <- make_chemistry_df(df)

  expect_no_error(
    .transform_schoeller_data(
      chemistry_df
    )
  )
})

test_that("Na + K is retained as NA when both sodium and potassium are missing", {
  chemistry_df <- .prepare_hydrochemical_schema(
    gw
  )

  chemistry_df <- chemistry_df |>
    dplyr::filter(
      !.analyte_id %in%
        c(
          "sodium",
          "potassium"
        )
    )

  result <- .transform_schoeller_data(
    chemistry_df
  )

  sodium_potassium <- result |>
    dplyr::filter(
      schoeller_axis == "Na + K"
    )

  expect_gt(
    nrow(sodium_potassium),
    0L
  )

  expect_true(
    all(
      is.na(
        sodium_potassium$analysis_result
      )
    )
  )

  expect_true(
    "Na + K" %in%
      levels(result$schoeller_axis)
  )
})

test_that("empty dataframe returns empty result", {
  df <- tibble::tibble(
    location_id = character(),
    sample_date = as.Date(character()),
    param_name = character(),
    analysis_result = numeric(),
    default_unit = character()
  )

  schema <- env_schema(
    df,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit
  )

  chemistry_df <- .prepare_hydrochemical_schema(
    schema
  )

  expect_no_error(
    result <- .transform_schoeller_data(
      chemistry_df
    )
  )

  expect_equal(
    nrow(result),
    0
  )
})

test_that("schoeller_plot returns a ggplot object", {
  df <- tibble::tribble(
    ~location_id , ~sample_date          , ~param_name               , ~analysis_result , ~default_unit ,
    "MW-1"       , as.Date("2024-01-01") , "Calcium, dissolved"      ,               40 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Magnesium, dissolved"    ,               10 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Sodium, dissolved"       ,               15 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Potassium, dissolved"    ,                2 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Chloride, total"         ,               20 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Sulfate, total"          ,               30 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Alkalinity, total (lab)" ,              100 , "mg/L"
  )

  p <- schoeller_plot(
    df,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit
  )

  expect_s3_class(
    p,
    "ggplot"
  )
})

test_that("schoeller_plot env_schema dispatch works", {
  df <- tibble::tribble(
    ~location_id , ~sample_date          , ~param_name               , ~analysis_result , ~default_unit ,
    "MW-1"       , as.Date("2024-01-01") , "Calcium, dissolved"      ,               40 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Magnesium, dissolved"    ,               10 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Sodium, dissolved"       ,               15 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Potassium, dissolved"    ,                2 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Chloride, total"         ,               20 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Sulfate, total"          ,               30 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Alkalinity, total (lab)" ,              100 , "mg/L"
  )

  schema <- env_schema(
    df,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit
  )

  p <- schoeller_plot(
    schema
  )

  expect_s3_class(
    p,
    "ggplot"
  )
})

test_that("both faceting options work", {
  df <- tibble::tribble(
    ~location_id , ~sample_date          , ~param_name               , ~analysis_result , ~default_unit ,
    "MW-1"       , as.Date("2024-01-01") , "Calcium, dissolved"      ,               40 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Magnesium, dissolved"    ,               10 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Sodium, dissolved"       ,               15 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Potassium, dissolved"    ,                2 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Chloride, total"         ,               20 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Sulfate, total"          ,               30 , "mg/L"        ,
    "MW-1"       , as.Date("2024-01-01") , "Alkalinity, total (lab)" ,              100 , "mg/L"
  )

  schema <- env_schema(
    df,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit
  )

  expect_no_error(
    schoeller_plot(
      schema,
      facet_var = "location_id"
    )
  )

  expect_no_error(
    schoeller_plot(
      schema,
      facet_var = "sample_date"
    )
  )
})

test_that("Schoeller retains six ions per observed sample", {
  chemistry_df <- .prepare_hydrochemical_schema(
    gw
  )

  result <- .transform_schoeller_data(
    chemistry_df
  )

  location_col <- location_var(chemistry_df)
  date_col <- sample_date_var(chemistry_df)

  counts <- result |>
    dplyr::count(
      dplyr::across(
        dplyr::all_of(
          c(location_col, date_col)
        )
      )
    )

  expect_true(
    all(counts$n == 6L)
  )

  expect_equal(
    levels(result$schoeller_axis),
    c(
      "Ca",
      "Mg",
      "Na + K",
      "Cl",
      "SO4",
      "Alk"
    )
  )
})

test_that("Schoeller preserves missing ions as NA", {
  chemistry_df <- .prepare_hydrochemical_schema(
    gw
  )

  chemistry_df <- chemistry_df |>
    dplyr::filter(
      .analyte_id != "chloride"
    )

  result <- .transform_schoeller_data(
    chemistry_df
  )

  chloride <- result |>
    dplyr::filter(
      schoeller_axis == "Cl"
    )

  expect_gt(
    nrow(chloride),
    0L
  )

  expect_true(
    all(is.na(chloride$analysis_result))
  )
})

test_that("Schoeller retains six ion categories per sample", {
  chemistry_df <- .prepare_hydrochemical_schema(
    gw
  )

  result <- .transform_schoeller_data(
    chemistry_df
  )

  location_col <- location_var(chemistry_df)
  date_col <- sample_date_var(chemistry_df)

  counts <- result |>
    dplyr::count(
      dplyr::across(
        dplyr::all_of(
          c(location_col, date_col)
        )
      )
    )

  expect_true(
    all(counts$n == 6L)
  )

  expect_equal(
    levels(result$schoeller_axis),
    c(
      "Ca",
      "Mg",
      "Na + K",
      "Cl",
      "SO4",
      "Alk"
    )
  )
})

test_that("Schoeller lines break at missing intermediate ions", {
  # Construct a deterministic Schoeller profile.
  #
  # Na + K is missing between Mg and Cl.
  # The line must not connect Mg directly to Cl.

  axis_levels <- c(
    "Ca",
    "Mg",
    "Na + K",
    "Cl",
    "SO4",
    "Alk"
  )

  df <- tibble::tibble(
    location_id = rep("MW-1", 6),
    sample_date = rep(
      as.Date("2024-01-01"),
      6
    ),
    schoeller_axis = factor(
      axis_levels,
      levels = axis_levels,
      ordered = TRUE
    ),
    analysis_result = c(
      4,
      2,
      NA_real_,
      3,
      5,
      6
    )
  )

  # Build the actual Schoeller plot.
  p <- .build_schoeller_base(
    df_plot = df,
    location_col = "location_id",
    sample_date_col = "sample_date",
    facet_var = "location_id"
  )

  built <- ggplot2::ggplot_build(p)

  # Identify the line layer.
  line_idx <- which(
    vapply(
      p$layers,
      function(layer) {
        inherits(
          layer$geom,
          "GeomLine"
        )
      },
      logical(1)
    )
  )

  expect_length(
    line_idx,
    1L
  )

  line_data <- built$data[[line_idx]]

  # The missing Na + K concentration must
  # remain missing in the built line data.
  expect_true(
    anyNA(line_data$y)
  )

  # Verify the missing value occurs at
  # the third Schoeller axis position.
  expect_true(
    any(
      line_data$x == 3 &
        is.na(line_data$y)
    )
  )

  # Confirm neighboring concentrations remain valid.
  expect_true(
    any(
      line_data$x == 2 &
        is.finite(line_data$y)
    )
  )

  expect_true(
    any(
      line_data$x == 4 &
        is.finite(line_data$y)
    )
  )
})

test_that("Schoeller assigns separate line groups across missing ions", {
  axis_levels <- c(
    "Ca",
    "Mg",
    "Na + K",
    "Cl",
    "SO4",
    "Alk"
  )

  df <- tibble::tibble(
    location_id = rep("MW-1", 6),
    sample_date = rep(
      as.Date("2024-01-01"),
      6
    ),
    schoeller_axis = factor(
      axis_levels,
      levels = axis_levels,
      ordered = TRUE
    ),
    analysis_result = c(
      4,
      2,
      NA_real_,
      3,
      5,
      6
    )
  )

  result <- .prepare_schoeller_line_groups(
    df,
    location_col = "location_id",
    sample_date_col = "sample_date"
  )

  # Ca and Mg belong to the first run.
  expect_equal(
    result$.schoeller_run[1:2],
    c(0L, 0L)
  )

  # Cl, SO4, and Alk belong to a new run.
  expect_equal(
    result$.schoeller_run[4:6],
    c(1L, 1L, 1L)
  )

  # Missing Na + K remains unavailable.
  expect_true(
    is.na(
      result$.schoeller_plot_result[3]
    )
  )

  # Both valid runs contain multiple points.
  expect_equal(
    length(unique(
      result$.schoeller_run[
        !is.na(result$.schoeller_plot_result)
      ]
    )),
    2L
  )
})

test_that("Schoeller retains isolated valid concentrations", {
  axis_levels <- c(
    "Ca",
    "Mg",
    "Na + K",
    "Cl",
    "SO4",
    "Alk"
  )

  df <- tibble::tibble(
    location_id = rep("MW-2", 6),
    sample_date = rep(
      as.Date("2012-06-20"),
      6
    ),
    schoeller_axis = factor(
      axis_levels,
      levels = axis_levels,
      ordered = TRUE
    ),
    analysis_result = c(
      NA_real_,
      NA_real_,
      NA_real_,
      2,
      NA_real_,
      NA_real_
    )
  )

  p <- .build_schoeller_base(
    df_plot = df,
    location_col = "location_id",
    sample_date_col = "sample_date",
    facet_var = "location_id"
  )

  expect_no_warning(
    ggplot2::ggplotGrob(p)
  )

  built <- ggplot2::ggplot_build(p)

  point_layers <- which(
    vapply(
      p$layers,
      function(layer) {
        inherits(layer$geom, "GeomPoint")
      },
      logical(1)
    )
  )

  expect_gt(
    length(point_layers),
    0L
  )

  points <- built$data[[point_layers[1]]]

  expect_true(
    any(
      is.finite(points$y)
    )
  )
})
