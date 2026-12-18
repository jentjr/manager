# tests/testthat/test-export-roundtrip.R

# ============================================================
# Comparison helper
# ============================================================

.expect_export_tables_equal <- function(
  expected,
  actual
) {
  expected <- as.data.frame(expected)
  actual <- as.data.frame(actual)

  # ----------------------------------------------------------
  # Structure
  # ----------------------------------------------------------

  testthat::expect_identical(
    names(actual),
    names(expected)
  )

  testthat::expect_equal(
    nrow(actual),
    nrow(expected)
  )

  # ----------------------------------------------------------
  # Dates
  # ----------------------------------------------------------

  testthat::expect_s3_class(
    actual$sample_date,
    "Date"
  )

  testthat::expect_identical(
    actual$sample_date,
    expected$sample_date
  )

  # ----------------------------------------------------------
  # All remaining values
  # ----------------------------------------------------------

  value_cols <- setdiff(
    names(expected),
    "sample_date"
  )

  for (col in value_cols) {
    x <- as.character(expected[[col]])
    y <- as.character(actual[[col]])

    testthat::expect_identical(
      y,
      x,
      info = paste(
        "Excel round-trip mismatch in column:",
        col
      )
    )
  }

  invisible(TRUE)
}

# ============================================================
# Restore canonical column names from Excel display names
# ============================================================

.restore_excel_column_names <- function(data) {
  name_map <- c(
    "Location ID" = "location_id",
    "Sample Date" = "sample_date",
    "Lab ID" = "lab_id"
  )

  nms <- names(data)

  matched <- nms %in% names(name_map)

  nms[matched] <- unname(
    name_map[nms[matched]]
  )

  names(data) <- nms

  data
}

# ============================================================
# Tests
# ============================================================

test_that("Excel export preserves dissolved and total analytes", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture()

  expected <- prepare_export(
    gw,
    layout = "wide",
    value_format = "display",
    include_sample_id = TRUE
  )

  expect_true(
    "As, dissolved (ug/L)" %in% names(expected)
  )

  expect_true(
    "As, total (ug/L)" %in% names(expected)
  )

  expect_true(
    "B, total (ug/L)" %in% names(expected)
  )

  expect_equal(
    expected[["B, total (ug/L)"]][1:2],
    c("1200", "1500")
  )

  expect_equal(
    nrow(expected),
    3L
  )
})


test_that("Excel export preserves sample identifiers", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture()

  expect_identical(
    sample_id_var(gw),
    "lab_id"
  )

  expected <- prepare_export(
    gw,
    layout = "wide",
    value_format = "display",
    include_sample_id = TRUE
  )

  expect_true(
    "lab_id" %in% names(expected)
  )

  expect_setequal(
    expected$lab_id,
    c("0001", "0002", "0003")
  )
})


test_that("zero reporting limits fall back to detection limits", {
  gw <- .make_export_fixture()

  censored_rows <- gw |>
    dplyr::filter(
      .censored
    )

  expect_true(
    all(
      censored_rows$.display_threshold > 0
    )
  )

  expect_true(
    all(
      grepl(
        "^<",
        censored_rows$.display_result
      )
    )
  )

  expect_true(
    all(
      censored_rows$.display_threshold_type == "detection_limit"
    )
  )

  expect_equal(
    censored_rows$.display_threshold,
    censored_rows$.detection_limit
  )
})


test_that("Excel display export survives complete round trip", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture()

  # --------------------------------------------------------
  # Prepare expected results
  # --------------------------------------------------------

  expected <- prepare_export(
    gw,
    layout = "wide",
    value_format = "display",
    include_sample_id = TRUE
  )

  # --------------------------------------------------------
  # Export
  # --------------------------------------------------------

  file <- tempfile(
    fileext = ".xlsx"
  )

  on.exit(
    unlink(file),
    add = TRUE
  )

  export_wells(
    gw,
    file = file,
    include_sample_id = TRUE,
    value_format = "display",
    consistent_columns = FALSE
  )

  expect_true(
    file.exists(file)
  )

  # --------------------------------------------------------
  # Verify worksheets
  # --------------------------------------------------------

  expect_setequal(
    openxlsx::getSheetNames(file),
    c("MW-1", "MW-2")
  )

  # --------------------------------------------------------
  # Read each worksheet
  # --------------------------------------------------------

  for (well in c("MW-1", "MW-2")) {
    expected_well <- gw |>
      dplyr::filter(
        location_id == well
      ) |>
      prepare_export(
        layout = "wide",
        value_format = "display",
        include_sample_id = TRUE
      )

    actual_well <- openxlsx::read.xlsx(
      file,
      sheet = well,
      detectDates = TRUE,
      check.names = FALSE,
      sep.names = " "
    )

    # Verify Excel display headers before normalization.
    expect_true(
      all(
        c(
          "Location ID",
          "Sample Date",
          "Lab ID"
        ) %in%
          names(actual_well)
      )
    )

    # Restore canonical names for round-trip comparison.
    actual_well <- .restore_excel_column_names(
      actual_well
    )

    .expect_export_tables_equal(
      expected_well,
      actual_well
    )
  }
})


test_that("Excel export preserves nondetect notation", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture()

  file <- tempfile(
    fileext = ".xlsx"
  )

  on.exit(
    unlink(file),
    add = TRUE
  )

  export_wells(
    gw,
    file = file,
    include_sample_id = TRUE,
    value_format = "display",
    consistent_columns = FALSE
  )

  actual <- openxlsx::read.xlsx(
    file,
    sheet = "MW-1",
    detectDates = TRUE,
    check.names = FALSE,
    sep.names = " "
  )

  expect_true(
    any(
      grepl(
        "^<",
        actual[["As, dissolved (ug/L)"]]
      )
    )
  )

  expect_true(
    any(
      grepl(
        "^<",
        actual[["As, total (ug/L)"]]
      )
    )
  )

  # Explicit expected reporting thresholds.

  expect_equal(
    actual[["As, dissolved (ug/L)"]][1],
    "<2"
  )

  expect_equal(
    actual[["As, total (ug/L)"]][2],
    "<7"
  )
})


test_that("Excel export preserves numeric analytical results", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture()

  expected <- prepare_export(
    gw,
    layout = "wide",
    value_format = "numeric",
    include_sample_id = TRUE
  )

  file <- tempfile(
    fileext = ".xlsx"
  )

  on.exit(
    unlink(file),
    add = TRUE
  )

  export_wells(
    gw,
    file = file,
    include_sample_id = TRUE,
    value_format = "numeric",
    consistent_columns = FALSE
  )

  for (well in c("MW-1", "MW-2")) {
    actual <- openxlsx::read.xlsx(
      file,
      sheet = well,
      detectDates = TRUE,
      check.names = FALSE,
      sep.names = " "
    )

    expected_well <- gw |>
      dplyr::filter(
        location_id == well
      ) |>
      prepare_export(
        layout = "wide",
        value_format = "numeric",
        include_sample_id = TRUE
      )

    numeric_cols <- names(expected_well)[
      vapply(
        expected_well,
        is.numeric,
        logical(1)
      )
    ]

    for (col in numeric_cols) {
      expect_equal(
        actual[[col]],
        expected_well[[col]],
        info = paste(
          "Numeric mismatch:",
          well,
          col
        )
      )
    }
  }
})


test_that("Excel export does not modify the input schema", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture()

  original <- gw

  file <- tempfile(
    fileext = ".xlsx"
  )

  on.exit(
    unlink(file),
    add = TRUE
  )

  export_wells(
    gw,
    file = file,
    include_sample_id = TRUE,
    value_format = "display",
    consistent_columns = FALSE
  )

  expect_identical(
    gw,
    original
  )

  expect_true(
    is_env_schema(gw)
  )

  expect_identical(
    schema_mapping(gw),
    schema_mapping(original)
  )
})

test_that("well worksheets contain analytes measured at each location", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture()

  file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(file), add = TRUE)

  export_wells(
    gw,
    file = file,
    include_sample_id = TRUE,
    value_format = "display",
    consistent_columns = FALSE
  )

  mw1 <- openxlsx::read.xlsx(
    file,
    sheet = "MW-1",
    detectDates = TRUE,
    sep.names = " "
  )

  mw2 <- openxlsx::read.xlsx(
    file,
    sheet = "MW-2",
    detectDates = TRUE,
    sep.names = " "
  )

  expect_true(
    "B, total (ug/L)" %in% names(mw1)
  )

  expect_false(
    "B, total (ug/L)" %in% names(mw2)
  )

  expect_true(
    all(
      c(
        "As, dissolved (ug/L)",
        "As, total (ug/L)"
      ) %in%
        names(mw2)
    )
  )
})

test_that("Excel worksheets have consistent display columns", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture()

  file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(file), add = TRUE)

  export_wells(
    gw,
    file = file,
    include_sample_id = TRUE,
    value_format = "display",
    consistent_columns = TRUE
  )

  mw1 <- openxlsx::read.xlsx(
    file,
    sheet = "MW-1",
    detectDates = TRUE,
    check.names = FALSE,
    sep.names = " ",
    skipEmptyCols = FALSE
  )

  mw2 <- openxlsx::read.xlsx(
    file,
    sheet = "MW-2",
    detectDates = TRUE,
    check.names = FALSE,
    sep.names = " "
  )

  expect_identical(
    names(mw1),
    names(mw2)
  )

  expect_true(
    "B, total (ug/L)" %in% names(mw2)
  )

  expect_true(
    all(
      is.na(mw2[["B, total (ug/L)"]])
    )
  )
})

test_that("Excel worksheets preserve numeric column types", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture()

  file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(file), add = TRUE)

  export_wells(
    gw,
    file = file,
    include_sample_id = TRUE,
    value_format = "numeric",
    consistent_columns = TRUE
  )

  mw2 <- openxlsx::read.xlsx(
    file,
    sheet = "MW-2",
    detectDates = TRUE,
    check.names = FALSE,
    sep.names = " ",
    skipEmptyCols = FALSE
  )

  expect_true(
    "B, total (ug/L)" %in% names(mw2)
  )

  expect_true(
    all(
      is.na(mw2[["B, total (ug/L)"]])
    )
  )
})

test_that("event Excel export preserves analytical results", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture() |>
    dplyr::filter(
      sample_date <= as.Date("2026-01-31")
    )

  prepared <- .prepare_event_export(
    gw,
    value_format = "display"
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
    value_format = "display",
    include_sample_dates = TRUE
  )

  actual <- openxlsx::read.xlsx(
    file,
    sheet = "Event Summary",
    startRow = 3,
    detectDates = TRUE,
    check.names = FALSE,
    sep.names = " "
  )

  expected <- prepared$results

  expect_identical(
    names(actual),
    names(expected)
  )

  expect_equal(
    nrow(actual),
    nrow(expected)
  )

  for (col in names(expected)) {
    expect_identical(
      as.character(actual[[col]]),
      as.character(expected[[col]]),
      info = paste(
        "Event export mismatch:",
        col
      )
    )
  }
})
