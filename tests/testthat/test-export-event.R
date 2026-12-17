test_that("event export supports different sampling dates across locations", {
  gw <- .make_export_fixture() |>
    dplyr::filter(
      sample_date <= as.Date("2026-01-31")
    )

  prepared <- .prepare_event_export(
    gw
  )

  expect_equal(
    prepared$sample_dates$sample_date[
      prepared$sample_dates$location == "MW-1"
    ],
    as.Date("2026-01-15")
  )

  expect_equal(
    prepared$sample_dates$sample_date[
      prepared$sample_dates$location == "MW-2"
    ],
    as.Date("2026-01-16")
  )
})

test_that("event export rejects multiple dates at one location", {
  gw <- .make_export_fixture()

  expect_error(
    .prepare_event_export(gw),
    "Multiple sampling dates"
  )
})

test_that("event export preserves analyte fractions", {
  gw <- .make_export_fixture() |>
    dplyr::filter(
      sample_date <= as.Date("2026-01-31")
    )

  prepared <- .prepare_event_export(
    gw,
    value_format = "display"
  )

  expect_true(
    "As, dissolved (ug/L)" %in%
      prepared$results[[1]]
  )

  expect_true(
    "As, total (ug/L)" %in%
      prepared$results[[1]]
  )
})

test_that("event export creates an Excel workbook", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture() |>
    dplyr::filter(
      sample_date <= as.Date("2026-01-31")
    )

  file <- tempfile(
    fileext = ".xlsx"
  )

  on.exit(
    unlink(file),
    add = TRUE
  )

  export_event(
    gw,
    file = file,
    start = "2026-01-01",
    end = "2026-01-31",
    include_sample_dates = TRUE
  )

  expect_true(
    file.exists(file)
  )

  expect_equal(
    openxlsx::getSheetNames(file),
    "Event Summary"
  )

  # Read the sampling-date row.
  dates <- openxlsx::read.xlsx(
    file,
    sheet = "Event Summary",
    rows = 1,
    colNames = FALSE,
    detectDates = TRUE,
    skipEmptyCols = FALSE
  )

  expect_equal(
    as.character(dates[[1]][1]),
    "Sample Date"
  )

  expect_equal(
    as.Date(dates[[2]][1]),
    as.Date("2026-01-15")
  )

  expect_equal(
    as.Date(dates[[3]][1]),
    as.Date("2026-01-16")
  )
})

test_that("event Excel dates align with monitoring locations", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture() |>
    dplyr::filter(
      sample_date <= as.Date("2026-01-31")
    )

  file <- tempfile(
    fileext = ".xlsx"
  )

  on.exit(
    unlink(file),
    add = TRUE
  )

  export_event(
    gw,
    file = file,
    start = "2026-01-01",
    end = "2026-01-31",
    include_sample_dates = TRUE
  )

  # Analytical header row starts at row 3.
  headers <- openxlsx::read.xlsx(
    file,
    sheet = "Event Summary",
    rows = 3,
    colNames = FALSE,
    skipEmptyCols = FALSE
  )

  location_cols <- as.character(
    unlist(
      headers[1, -1],
      use.names = FALSE
    )
  )

  dates <- openxlsx::read.xlsx(
    file,
    sheet = "Event Summary",
    rows = 1,
    colNames = FALSE,
    detectDates = TRUE,
    skipEmptyCols = FALSE
  )

  date_values <- as.Date(
    unlist(
      dates[1, -1],
      use.names = FALSE
    )
  )

  names(date_values) <- location_cols

  expect_equal(
    date_values[["MW-1"]],
    as.Date("2026-01-15")
  )

  expect_equal(
    date_values[["MW-2"]],
    as.Date("2026-01-16")
  )
})

test_that("event CSV preserves sampling dates", {
  skip_if_not_installed("readr")

  gw <- .make_export_fixture() |>
    dplyr::filter(
      sample_date <= as.Date("2026-01-31")
    )

  file <- tempfile(
    fileext = ".csv"
  )

  on.exit(
    unlink(file),
    add = TRUE
  )

  export_event(
    gw,
    file = file,
    start = "2026-01-01",
    end = "2026-01-31",
    include_sample_dates = TRUE
  )

  actual <- readr::read_csv(
    file,
    col_types = readr::cols(
      .default = readr::col_character()
    ),
    show_col_types = FALSE
  )

  expect_equal(
    actual[[1]][1],
    "Sample Date"
  )

  expect_equal(
    actual[["MW-1"]][1],
    "2026-01-15"
  )

  expect_equal(
    actual[["MW-2"]][1],
    "2026-01-16"
  )
})

test_that("event export rejects duplicate analytical measurements", {
  gw <- .make_export_fixture() |>
    dplyr::filter(
      sample_date <= as.Date("2026-01-31")
    )

  duplicate_row <- gw |>
    dplyr::filter(
      location_id == "MW-1",
      param_name == "Arsenic, total"
    )

  duplicate_data <- dplyr::bind_rows(
    gw,
    duplicate_row
  )

  expect_error(
    .prepare_event_export(
      duplicate_data,
      duplicate = "error"
    ),
    "Duplicate analytical results"
  )
})

test_that("event export rejects repeated sampling dates at one location", {
  gw <- .make_export_fixture()

  expect_error(
    .prepare_event_export(
      gw
    ),
    "Multiple sampling dates"
  )
})
