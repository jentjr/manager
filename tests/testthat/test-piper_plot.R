library(testthat)
library(dplyr)

# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------
piper_fixture <- tibble::tribble(
  ~location_id  , ~sample_date          , ~param_name , ~analysis_result ,
  ~default_unit ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Calcium"     , 20.039                , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Magnesium"   , 12.1525               , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Sodium"      , 22.9898               , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Potassium"   , 39.0983               , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Chloride"    , 35.453                , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Fluoride"    , 18.9984               , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Bicarbonate" , 61.0168               , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Sulfate"     , 48.03                 , "mg/L"
)

piper_fixture_schema <- function() {
  env_schema(
    piper_fixture,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit
  )
}

piper_plot_df <- function(df = gw_piper, ...) {
  piper_plot(
    df,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit,
    ...
  )
}

piper_plot_schema <- function(df = gw_piper, ...) {
  piper_plot(
    build_schema(df),
    ...
  )
}

piper_scale_df <- function() {
  bind_rows(
    gw_piper,

    tibble::tribble(
      ~location_id             ,
      ~sample_date             ,
      ~param_name              ,
      ~analysis_result         ,
      ~default_unit            ,

      "MW-1"                   ,
      as.Date("2020-01-01")    ,
      "Total Dissolved Solids" ,
                           250 ,
      "mg/L"                   ,

      "MW-2"                   ,
      as.Date("2020-01-01")    ,
      "Total Dissolved Solids" ,
                           325 ,
      "mg/L"
    )
  )
}

# ------------------------------------------------------------------------------
# S3 dispatch
# ------------------------------------------------------------------------------

test_that("data.frame method dispatches correctly", {
  p <- piper_plot_df()

  expect_s3_class(
    p,
    "ggplot"
  )
})

test_that("data.frame method requires mappings", {
  expect_error(
    piper_plot(gw_piper),
    "location.*sample_date.*analyte.*result"
  )
})

test_that("env_schema method returns ggplot", {
  p <- piper_plot_schema()

  expect_s3_class(
    p,
    "ggplot"
  )
})

# ------------------------------------------------------------------------------
# Plot metadata
# ------------------------------------------------------------------------------

test_that("title is applied", {
  p <- piper_plot_schema(
    title = "Test Piper Plot"
  )

  expect_equal(
    p$labels$title,
    "Test Piper Plot"
  )
})

test_that("plotmath labels are accepted", {
  expect_no_error(
    piper_plot_schema(
      x_cation_label = "Ca~phantom()^+2",
      y_cation_label = "Mg~phantom()^+2",
      z_anion_label = "SO[4]^-2"
    )
  )
})

# ------------------------------------------------------------------------------
# Grouping validation
# ------------------------------------------------------------------------------

test_that("valid group assignments are accepted", {
  group_df <- gw_piper |>
    distinct(location_id) |>
    mutate(
      group = c("A", "B")
    )

  df <- left_join(
    gw_piper,
    group_df,
    by = "location_id"
  )

  expect_no_error(
    piper_plot_schema(
      df,
      group_col = "group"
    )
  )
})

test_that("multiple groups per location error", {
  df <- gw_piper

  df$group <- "A"

  first_location <- unique(
    df$location_id
  )[1]

  df$group[
    df$location_id == first_location
  ] <- rep(
    c("A", "B"),
    length.out = sum(
      df$location_id == first_location
    )
  )

  expect_error(
    piper_plot_schema(
      df,
      group_col = "group"
    ),

    "must contain only one value per location"
  )
})

# ------------------------------------------------------------------------------
# Scale analyte
# ------------------------------------------------------------------------------

test_that("scale_analyte is supported", {
  expect_no_error(
    piper_plot_schema(
      piper_scale_df(),
      scale_analyte = "tds"
    )
  )
})

test_that("scale_analyte returns a ggplot", {
  p <- piper_plot_schema(
    piper_scale_df(),
    scale_analyte = "tds"
  )

  expect_s3_class(
    p,
    "ggplot"
  )
})

test_that("multiple scale analytes error", {
  expect_error(
    piper_plot_schema(
      piper_scale_df(),
      scale_analyte = c(
        "tds",
        "chloride"
      )
    ),

    "single canonical analyte identifier"
  )
})

test_that("unavailable scale analyte warns", {
  expect_warning(
    piper_plot_schema(
      scale_analyte = "does_not_exist"
    )
  )
})

# ------------------------------------------------------------------------------
# Plot structure
# ------------------------------------------------------------------------------

test_that("plot contains layers", {
  p <- piper_plot_schema()

  expect_gt(
    length(p$layers),
    0
  )
})

test_that("plot uses a coordinate system", {
  p <- piper_plot_schema()

  expect_true(
    inherits(
      p$coordinates,
      "Coord"
    )
  )
})

# ------------------------------------------------------------------------------
# Piper data generation
# ------------------------------------------------------------------------------

test_that("piper transformation returns coordinate columns", {
  piper_df <- .transform_piper_data(
    build_schema(),

    x_cation = "calcium",
    y_cation = "magnesium",

    z_cation = c(
      "sodium",
      "potassium"
    ),

    x_anion = c(
      "chloride",
      "fluoride"
    ),

    y_anion = "bicarbonate",

    z_anion = "sulfate"
  )

  expect_true(
    all(
      c(
        "cation_x",
        "cation_y",
        "anion_x",
        "anion_y",
        "diamond_x",
        "diamond_y"
      ) %in%
        names(piper_df)
    )
  )
})

test_that("default piper coordinates contain complete cases", {
  out <- suppressWarnings(
    piper_data(gw)
  )

  expect_gt(
    sum(
      complete.cases(
        out[,
          c(
            "cation_x",
            "cation_y",
            "anion_x",
            "anion_y",
            "diamond_x",
            "diamond_y"
          )
        ]
      )
    ),

    0
  )
})

test_that("hydrochemical preparation supports component aggregation", {
  chemistry_df <- .prepare_hydrochemical_schema(
    gw
  )

  components <- .create_geochemical_components(
    chemistry_df,
    .hydrochem_components()
  )

  expect_gt(
    sum(!is.na(components$calcium)),
    0
  )

  expect_gt(
    sum(!is.na(components$magnesium)),
    0
  )

  expect_gt(
    sum(!is.na(components$chloride)),
    0
  )

  expect_gt(
    sum(!is.na(components$alkalinity)),
    0
  )
})

test_that("piper_data supports custom analyte selections", {
  out <- suppressWarnings(
    piper_data(
      gw,
      x_anion = "chloride"
    )
  )

  expect_gt(
    sum(!is.na(out$anion_x)),
    0
  )
})

test_that("custom analytes are included during Piper preparation", {
  out <- suppressWarnings(
    piper_data(
      gw,
      x_anion = c(
        "chloride",
        "fluoride"
      )
    )
  )

  expect_gt(
    sum(!is.na(out$anion_x)),
    0
  )
})

test_that("custom cation analytes are supported", {
  out <- suppressWarnings(
    piper_data(
      gw,
      z_cation = c(
        "sodium",
        "potassium"
      )
    )
  )

  expect_gt(
    sum(!is.na(out$cation_x)),
    0
  )
})

test_that("piper data returns finite coordinates", {
  out <- suppressWarnings(
    piper_data(
      gw
    )
  )

  expect_true(
    all(
      is.finite(
        out$diamond_x
      ) |
        is.na(
          out$diamond_x
        )
    )
  )

  expect_true(
    all(
      is.finite(
        out$diamond_y
      ) |
        is.na(
          out$diamond_y
        )
    )
  )
})

# ------------------------------------------------------------------------------
# Regression guard
# ------------------------------------------------------------------------------

test_that("piper_plot remains constructible with default hydrochemical analytes", {
  expect_no_error({
    p <- piper_plot_schema()

    expect_s3_class(
      p,
      "ggplot"
    )
  })
})

test_that("hydrochemical preparation produces non-missing Piper components", {
  components <- .prepare_hydrochemical_schema(
    build_schema()
  ) |>
    .create_geochemical_components(
      .hydrochem_components()
    )

  expect_gt(
    sum(!is.na(components$calcium)),
    0
  )

  expect_gt(
    sum(!is.na(components$alkalinity)),
    0
  )
})

test_that("hydrochem components contain expected names", {
  expect_setequal(
    names(
      .hydrochem_components()
    ),

    c(
      "calcium",
      "magnesium",
      "sodium",
      "potassium",
      "sodium_potassium",
      "fluoride",
      "chloride",
      "sulfate",
      "alkalinity"
    )
  )
})

test_that("piper_data warns when chemistry is incomplete", {
  expect_warning(
    piper_data(gw),
    "insufficient major-ion chemistry"
  )
})

test_that("known Piper coordinates are correct", {
  out <- suppressWarnings(
    piper_data(
      piper_fixture_schema()
    )
  )

  expect_equal(
    out$cation_x,
    62.5,
    tolerance = 1e-4
  )

  expect_equal(
    out$cation_y,
    21.65063509,
    tolerance = 1e-4
  )

  expect_equal(
    out$anion_x,
    182.5,
    tolerance = 1e-4
  )

  expect_equal(
    out$anion_y,
    21.65063509,
    tolerance = 1e-4
  )

  expect_equal(
    out$diamond_x,
    122.5,
    tolerance = 1e-4
  )

  expect_equal(
    out$diamond_y,
    125.5736835,
    tolerance = 1e-4
  )
})

test_that("Piper component aggregation is correct", {
  chemistry_df <-
    .prepare_hydrochemical_schema(
      piper_fixture_schema()
    )

  components <-
    .create_geochemical_components(
      chemistry_df,
      .hydrochem_components()
    )

  expect_equal(
    components$calcium,
    1,
    tolerance = 0.01
  )

  expect_equal(
    components$magnesium,
    1,
    tolerance = 0.01
  )

  expect_equal(
    components$chloride,
    1,
    tolerance = 0.01
  )

  expect_equal(
    components$fluoride,
    1,
    tolerance = 0.01
  )

  expect_equal(
    components$alkalinity,
    1,
    tolerance = 0.01
  )
})

test_that("scale analyte column is returned", {
  out <- suppressWarnings(
    piper_data(
      build_schema(
        piper_scale_df()
      ),
      scale_analyte = "tds"
    )
  )

  expect_true(
    "tds" %in%
      names(out)
  )
})
test_that("hydrochemical component helper contains expected Piper components", {
  expect_setequal(
    names(
      .hydrochem_components()
    ),

    c(
      "calcium",
      "magnesium",
      "sodium",
      "potassium",
      "sodium_potassium",
      "fluoride",
      "chloride",
      "sulfate",
      "alkalinity"
    )
  )
})

test_that("fixture produces expected hydrochemical components", {
  components <-
    .prepare_hydrochemical_schema(
      piper_fixture_schema()
    ) |>

    .create_geochemical_components(
      .hydrochem_components()
    )

  expect_equal(
    components$calcium,
    1,
    tolerance = 0.02
  )

  expect_equal(
    components$chloride,
    1,
    tolerance = 0.02
  )

  expect_equal(
    components$fluoride,
    1,
    tolerance = 0.02
  )
})
