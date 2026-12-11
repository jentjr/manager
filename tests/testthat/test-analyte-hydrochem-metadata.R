test_that("analyte_tbl contains hydrochemical metadata columns", {
  expect_true(
    all(
      c(
        "is_cation",
        "is_anion",
        "is_hydrochem_major",
        "hydrochem_component"
      ) %in%
        names(analyte_tbl)
    )
  )
})

test_that("calcium is classified correctly", {
  ca <- analyte_tbl |>
    dplyr::filter(
      analyte_id == "calcium"
    )

  expect_equal(
    nrow(ca),
    1
  )

  expect_true(
    ca$is_cation
  )

  expect_false(
    ca$is_anion
  )

  expect_true(
    ca$is_hydrochem_major
  )

  expect_equal(
    ca$hydrochem_component,
    "calcium"
  )
})

test_that("bicarbonate maps to alkalinity hydrochemical component", {
  bicarbonate <- analyte_tbl |>
    dplyr::filter(
      analyte_id == "bicarbonate"
    )

  expect_equal(
    nrow(bicarbonate),
    1
  )

  expect_true(
    bicarbonate$is_anion
  )

  expect_false(
    bicarbonate$is_cation
  )

  expect_true(
    bicarbonate$is_hydrochem_major
  )

  expect_equal(
    bicarbonate$hydrochem_component,
    "alkalinity"
  )
})

test_that("nitrate remains a major ion but is not a hydrochemical major ion", {
  nitrate <- analyte_tbl |>
    dplyr::filter(
      analyte_id == "nitrate"
    )

  expect_equal(
    nrow(nitrate),
    1
  )

  expect_true(
    nitrate$is_major_ion
  )

  expect_false(
    nitrate$is_hydrochem_major
  )

  expect_true(
    nitrate$is_anion
  )
})

test_that("hydrochemical major ions have hydrochemical components assigned", {
  hydrochem <- analyte_tbl |>
    dplyr::filter(
      is_hydrochem_major
    )

  expect_true(
    nrow(hydrochem) > 0
  )

  expect_false(
    any(
      is.na(
        hydrochem$hydrochem_component
      )
    )
  )
})

test_that("non-hydrochemical analytes do not receive hydrochemical components", {
  non_hydrochem <- analyte_tbl |>
    dplyr::filter(
      !is_hydrochem_major
    )

  expect_true(
    all(
      is.na(
        non_hydrochem$hydrochem_component
      )
    )
  )
})

test_that("hydrochemical component assignments are correct", {
  expected <- tibble::tribble(
    ~analyte_id   , ~hydrochem_component ,
    "calcium"     , "calcium"            ,
    "magnesium"   , "magnesium"          ,
    "sodium"      , "sodium"             ,
    "potassium"   , "potassium"          ,
    "chloride"    , "chloride"           ,
    "sulfate"     , "sulfate"            ,
    "bicarbonate" , "alkalinity"
  )

  observed <- analyte_tbl |>
    dplyr::filter(
      analyte_id %in%
        expected$analyte_id
    ) |>
    dplyr::select(
      analyte_id,
      hydrochem_component
    ) |>
    dplyr::arrange(
      analyte_id
    )

  expect_equal(
    observed,
    expected |>
      dplyr::arrange(
        analyte_id
      )
  )
})

test_that("cation and anion flags are mutually exclusive", {
  expect_false(
    any(
      analyte_tbl$is_cation &
        analyte_tbl$is_anion,
      na.rm = TRUE
    )
  )
})

test_that("hydrochemical major ions are limited to expected analytes", {
  expected_ids <- c(
    "calcium",
    "magnesium",
    "sodium",
    "potassium",
    "chloride",
    "sulfate",
    "fluoride",
    "bicarbonate"
  )

  observed_ids <- analyte_tbl |>
    dplyr::filter(
      is_hydrochem_major
    ) |>
    dplyr::pull(
      analyte_id
    )

  expect_setequal(
    observed_ids,
    expected_ids
  )
})

test_that("analyte_tbl validates successfully", {
  expect_no_error(
    validate_analyte_tbl(
      analyte_tbl
    )
  )
})

test_that("all hydrochemical major ions are major ions", {
  hydrochem <- analyte_tbl |>
    dplyr::filter(
      is_hydrochem_major
    )

  expect_true(
    all(
      hydrochem$is_major_ion
    )
  )
})

test_that("hydrochemical component mappings are unique", {
  components <- analyte_tbl |>
    dplyr::filter(
      is_hydrochem_major
    ) |>
    dplyr::count(
      analyte_id
    )

  expect_true(
    all(
      components$n == 1
    )
  )
})
