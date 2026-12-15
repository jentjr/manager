test_that("ternary coordinates match known compositions", {
  result <- manager:::.calculate_ternary_coordinates(
    left = c(100, 0, 0, 1),
    top = c(0, 100, 0, 1),
    right = c(0, 0, 100, 1)
  )

  expect_equal(
    result$x,
    c(0, 50, 100, 50)
  )

  expect_equal(
    result$y,
    c(
      0,
      sqrt(3) / 2 * 100,
      0,
      sqrt(3) / 2 * 100 / 3
    )
  )

  expect_equal(
    result$left_pct +
      result$top_pct +
      result$right_pct,
    rep(100, 4),
    tolerance = 1e-10
  )
})

test_that("incomplete chemistry produces missing coordinates", {
  result <- manager:::.calculate_ternary_coordinates(
    left = c(1, 1, 0),
    top = c(NA, 1, 0),
    right = c(1, -1, 0)
  )

  expect_true(all(is.na(result$x)))
  expect_true(all(is.na(result$y)))
})
