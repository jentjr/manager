test_that(".hydrochem_metadata returns expected metadata columns", {
  metadata <- .hydrochem_metadata()

  expect_true(
    is.data.frame(metadata)
  )

  expect_true(
    all(
      c(
        "analyte_id",
        "is_hydrochem_major",
        "is_cation",
        "is_anion",
        "hydrochem_component"
      ) %in%
        names(metadata)
    )
  )
})

test_that(".hydrochem_metadata returns unique analyte metadata", {
  metadata <- .hydrochem_metadata()

  expect_equal(
    nrow(metadata),
    dplyr::n_distinct(
      metadata$analyte_id
    )
  )
})

test_that(".hydrochem_ids returns expected analyte identifiers", {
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

test_that(".cation_ids returns hydrochemical cations", {
  expect_setequal(
    .cation_ids(),
    c(
      "calcium",
      "magnesium",
      "sodium",
      "potassium"
    )
  )
})

test_that(".anion_ids returns hydrochemical anions", {
  expect_setequal(
    .anion_ids(),
    c(
      "chloride",
      "sulfate",
      "fluoride",
      "bicarbonate"
    )
  )
})

test_that("hydrochemical cations and anions are mutually exclusive", {
  expect_length(
    intersect(
      .cation_ids(),
      .anion_ids()
    ),
    0
  )
})

test_that("hydrochemical cations and anions reconstruct hydrochemical analytes", {
  expect_setequal(
    c(
      .cation_ids(),
      .anion_ids()
    ),
    .hydrochem_ids()
  )
})

test_that("hydrochemical analytes are marked as hydrochemical majors", {
  metadata <- .hydrochem_metadata()

  expect_true(
    all(
      metadata$is_hydrochem_major
    )
  )
})

test_that("bicarbonate maps to alkalinity component", {
  bicarbonate <- .hydrochem_metadata() |>
    dplyr::filter(
      analyte_id == "bicarbonate"
    )

  expect_equal(
    bicarbonate$hydrochem_component,
    "alkalinity"
  )
})

test_that("hydrochemical component assignments are complete", {
  metadata <- .hydrochem_metadata()

  expect_false(
    any(
      is.na(
        metadata$hydrochem_component
      )
    )
  )
})

test_that("all hydrochemical analytes are classified as major ions", {
  metadata <- .hydrochem_metadata()

  expect_true(
    all(
      metadata$is_major_ion
    )
  )
})

test_that("hydrochemical metadata contains expected analytes", {
  metadata <- .hydrochem_metadata()

  expect_setequal(
    metadata$analyte_id,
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
