test_that("dominant cations are classified correctly", {
  result <- .classify_hydrochemical_component(
    left = c(70, 10, 20, 40),
    top = c(20, 75, 20, 35),
    right = c(10, 15, 60, 25),
    labels = c(
      "Calcium",
      "Magnesium",
      "Sodium-Potassium"
    )
  )

  expect_equal(
    result,
    c(
      "Calcium",
      "Magnesium",
      "Sodium-Potassium",
      "Mixed"
    )
  )
})

test_that("tied dominant components are classified as mixed", {
  result <- .classify_hydrochemical_component(
    left = 50,
    top = 50,
    right = 0,
    labels = c(
      "Calcium",
      "Magnesium",
      "Sodium-Potassium"
    )
  )

  expect_equal(
    result,
    "Mixed"
  )
})

test_that("incomplete chemistry does not receive a facies", {
  result <- .classify_hydrochemical_component(
    left = NA_real_,
    top = 40,
    right = 60,
    labels = c(
      "Calcium",
      "Magnesium",
      "Sodium-Potassium"
    )
  )

  expect_true(
    is.na(result)
  )
})

test_that("known Piper coordinates produce calcium-bicarbonate facies", {
  cations <- .calculate_cation_triangle(
    left = 70,
    top = 20,
    right = 10
  )

  anions <- .calculate_anion_triangle(
    left = 75,
    top = 15,
    right = 10
  )

  df <- tibble::tibble(
    cation_x = cations$cation_x,
    cation_y = cations$cation_y,
    anion_x = anions$anion_x,
    anion_y = anions$anion_y
  )

  result <- .transform_piper_facies(df)

  expect_equal(
    result$cation_facies,
    "Calcium"
  )

  expect_equal(
    result$anion_facies,
    "Bicarbonate"
  )

  expect_equal(
    result$water_type,
    "Calcium-Bicarbonate"
  )
})

test_that("facies classification respects dominance threshold", {
  result <- .classify_hydrochemical_component(
    left = 55,
    top = 30,
    right = 15,
    labels = c(
      "Calcium",
      "Magnesium",
      "Sodium-Potassium"
    ),
    threshold = 60
  )

  expect_equal(
    result,
    "Mixed"
  )
})

test_that("facies dominance thresholds are validated", {
  for (threshold in c(
    -1,
    0,
    30,
    101,
    NA_real_
  )) {
    expect_error(
      .classify_hydrochemical_component(
        left = 70,
        top = 20,
        right = 10,
        labels = c("A", "B", "C"),
        threshold = threshold
      )
    )
  }
})

test_that("Piper facies labels are disabled by default", {
  p <- suppressWarnings(
    piper_plot(gw)
  )

  expect_s3_class(
    p,
    "ggplot"
  )
})

test_that("Piper supports unique facies labels", {
  p <- suppressWarnings(
    piper_plot(
      gw,
      facies_labels = "unique"
    )
  )

  expect_s3_class(
    p,
    "ggplot"
  )

  expect_no_error(
    ggplot2::ggplot_build(p)
  )
})

test_that("Piper supports all sample facies labels", {
  p <- suppressWarnings(
    piper_plot(
      gw,
      facies_labels = "all"
    )
  )

  expect_no_error(
    ggplot2::ggplot_build(p)
  )
})

test_that("Piper rejects invalid facies labeling modes", {
  expect_error(
    suppressWarnings(
      piper_plot(
        gw,
        facies_labels = "invalid"
      )
    )
  )
})

test_that("Unique facies labels represent distinct water types", {
  facies <- suppressWarnings(
    piper_facies(gw)
  )

  expected <- facies |>
    dplyr::filter(
      !is.na(water_type)
    ) |>
    dplyr::distinct(water_type) |>
    nrow()

  expect_equal(
    expected,
    3L
  )
})
