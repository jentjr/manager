# tests/testthat/test-prepare-chemistry-category.R

test_that(".prepare_hydrochemical_data selects hydrochemical analytes", {
  prepared <- .prepare_hydrochemical_data(
    gw
  )

  expect_true(
    nrow(prepared) > 0
  )

  expect_true(
    all(
      prepared$.analyte_id %in%
        .hydrochem_ids()
    )
  )
})

test_that(".prepare_hydrochemical_data returns only hydrochemical analytes", {
  prepared <- .prepare_hydrochemical_data(
    gw
  )

  expect_setequal(
    unique(
      prepared$.analyte_id
    ),
    intersect(
      .hydrochem_ids(),
      unique(
        analyte_id(gw)
      )
    )
  )
})

test_that(".prepare_hydrochemical_data produces meq columns", {
  prepared <- .prepare_hydrochemical_data(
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

test_that(".prepare_hydrochemical_data assigns meq units", {
  prepared <- .prepare_hydrochemical_data(
    gw
  )

  expect_true(
    all(
      prepared$.analysis_unit_meq == "meq/L"
    )
  )
})

test_that(".prepare_trace_metal_chemistry selects trace metals", {
  prepared <- .prepare_trace_metal_chemistry(
    gw
  )

  expect_true(
    nrow(prepared) > 0
  )

  expect_true(
    all(
      prepared$.analyte_id %in%
        .trace_metal_ids()
    )
  )
})

test_that(".prepare_trace_metal_chemistry excludes non-trace-metals", {
  prepared <- .prepare_trace_metal_chemistry(
    gw
  )

  expect_false(
    any(
      prepared$.analyte_id %in%
        .hydrochem_ids()
    )
  )
})

test_that(".prepare_radionuclide_chemistry selects radionuclides", {
  prepared <- .prepare_radionuclide_chemistry(
    gw
  )

  expect_true(
    all(
      prepared$.analyte_id %in%
        .radionuclide_ids()
    )
  )
})

test_that(".prepare_general_chemistry_data selects general chemistry analytes", {
  prepared <- .prepare_general_chemistry_data(
    gw
  )

  expect_true(
    all(
      prepared$.analyte_id %in%
        .general_chemistry_ids()
    )
  )
})

test_that("all chemistry category preparations return env_schema", {
  expect_s3_class(
    .prepare_hydrochemical_data(gw),
    "env_schema"
  )

  expect_s3_class(
    .prepare_trace_metal_chemistry(gw),
    "env_schema"
  )

  expect_s3_class(
    .prepare_radionuclide_chemistry(gw),
    "env_schema"
  )

  expect_s3_class(
    .prepare_general_chemistry_data(gw),
    "env_schema"
  )
})

test_that("all chemistry category preparations return valid env_schema objects", {
  expect_no_error(
    validate_env_schema(
      .prepare_hydrochemical_data(gw)
    )
  )

  expect_no_error(
    validate_env_schema(
      .prepare_trace_metal_chemistry(gw)
    )
  )

  expect_no_error(
    validate_env_schema(
      .prepare_radionuclide_chemistry(gw)
    )
  )

  expect_no_error(
    validate_env_schema(
      .prepare_general_chemistry_data(gw)
    )
  )
})
