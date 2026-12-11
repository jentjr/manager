test_that(".get_meq_conversion_factors returns expected columns", {
  result <- .get_meq_conversion_factors()

  expect_true(
    all(
      c(
        "analyte_id",
        "std_unit",
        "meq_factor"
      ) %in%
        names(result)
    )
  )
})

test_that(".get_meq_conversion_factors normalizes standard units", {
  lookup <- analyte_tbl

  lookup$std_unit[
    lookup$analyte_id == "calcium"
  ] <- " MG/L "

  result <- .get_meq_conversion_factors(
    lookup
  )

  expect_equal(
    result$std_unit[
      result$analyte_id == "calcium"
    ],
    "mg/L"
  )
})

test_that(".get_meq_conversion_factors preserves analyte ids", {
  result <- .get_meq_conversion_factors()

  expect_true(
    all(
      !is.na(
        result$analyte_id
      )
    )
  )
})

test_that("hydrochemical analytes have meq factors", {
  result <- .get_meq_conversion_factors()

  hydrochem <- result |>
    dplyr::filter(
      analyte_id %in%
        .hydrochem_ids()
    )

  expect_false(
    any(
      is.na(
        hydrochem$meq_factor
      )
    )
  )
})
