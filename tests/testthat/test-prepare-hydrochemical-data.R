test_that("prepare_hydrochemical_data selects hydrochemical analytes", {
  prepared <-
    prepare_hydrochemical_data(
      gw
    )

  expect_true(
    all(
      prepared$.analyte_id %in%
        .hydrochem_ids()
    )
  )
})

test_that("prepare_hydrochemical_data creates meq columns", {
  prepared <-
    prepare_hydrochemical_data(
      gw
    )

  expect_true(
    ".analysis_result_meq" %in%
      names(prepared)
  )

  expect_true(
    ".analysis_unit_meq" %in%
      names(prepared)
  )
})

test_that("prepare_hydrochemical_data assigns meq units", {
  prepared <-
    prepare_hydrochemical_data(
      gw
    )

  expect_true(
    all(
      prepared$.analysis_unit_meq == "meq/L"
    )
  )
})

test_that("hydrochemical ids match expected analytes", {
  expect_setequal(
    .hydrochem_ids(),
    c(
      "calcium",
      "magnesium",
      "sodium",
      "potassium",
      "chloride",
      "sulfate",
      "fluoride",
      "bicarbonate"
    )
  )
})
