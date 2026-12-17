test_that("wide conversion preserves numeric values", {
  df <- tibble::tibble(
    location_id = c(
      "MW-1",
      "MW-1",
      "MW-2",
      "MW-2"
    ),
    sample_date = as.Date(
      rep("2026-01-15", 4)
    ),
    param_name = c(
      "Arsenic",
      "Boron",
      "Arsenic",
      "Boron"
    ),
    analysis_result = c(
      0.005,
      1.2,
      0.008,
      1.5
    )
  )

  result <- to_wide(df)

  expect_equal(
    result$Arsenic,
    c(0.005, 0.008)
  )

  expect_equal(
    result$Boron,
    c(1.2, 1.5)
  )
})


test_that("duplicate results generate an error", {
  df <- tibble::tibble(
    location_id = c("MW-1", "MW-1"),
    sample_date = as.Date(
      c("2026-01-15", "2026-01-15")
    ),
    param_name = c("Arsenic", "Arsenic"),
    analysis_result = c(0.005, 0.006)
  )

  expect_error(
    to_wide(df),
    "Duplicate analytical results"
  )
})


test_that("sample identifiers distinguish samples", {
  df <- tibble::tibble(
    location_id = c("MW-1", "MW-1"),
    sample_date = as.Date(
      c("2026-01-15", "2026-01-15")
    ),
    lab_id = c("S1", "S2"),
    param_name = c("Arsenic", "Arsenic"),
    analysis_result = c(0.005, 0.006)
  )

  result <- to_wide(
    df,
    lab_id = "lab_id"
  )

  expect_equal(
    nrow(result),
    2L
  )

  expect_equal(
    result$Arsenic,
    c(0.005, 0.006)
  )
})


test_that("first duplicate strategy is deterministic", {
  df <- tibble::tibble(
    location_id = c("MW-1", "MW-1"),
    sample_date = as.Date(
      c("2026-01-15", "2026-01-15")
    ),
    param_name = c("Arsenic", "Arsenic"),
    analysis_result = c(0.005, 0.006)
  )

  result <- to_wide(
    df,
    duplicate = "first"
  )

  expect_equal(
    result$Arsenic,
    0.005
  )
})


test_that("last duplicate strategy is deterministic", {
  df <- tibble::tibble(
    location_id = c("MW-1", "MW-1"),
    sample_date = as.Date(
      c("2026-01-15", "2026-01-15")
    ),
    param_name = c("Arsenic", "Arsenic"),
    analysis_result = c(0.005, 0.006)
  )

  result <- to_wide(
    df,
    duplicate = "last"
  )

  expect_equal(
    result$Arsenic,
    0.006
  )
})


test_that("ordinary data frames support tidy preparation", {
  df <- tibble::tibble(
    location_id = "MW-1",
    analysis_result = 0.005
  )

  result <- prepare_export(df)

  expect_s3_class(
    result,
    "tbl_df"
  )

  expect_equal(
    result,
    df
  )
})


test_that("ordinary data frames reject schema layouts", {
  df <- tibble::tibble(
    location_id = "MW-1",
    analysis_result = 0.005
  )

  expect_error(
    prepare_export(
      df,
      layout = "wide"
    ),
    "require an env_schema"
  )
})


test_that("CSV export preserves analytical values", {
  skip_if_not_installed("readr")

  df <- tibble::tibble(
    location_id = "MW-1",
    analysis_result = 0.005
  )

  file <- tempfile(
    fileext = ".csv"
  )

  export_data(
    df,
    file = file
  )

  result <- readr::read_csv(
    file,
    show_col_types = FALSE
  )

  expect_equal(
    result$analysis_result,
    0.005
  )
})


test_that("Excel export creates a workbook", {
  skip_if_not_installed("openxlsx")

  df <- tibble::tibble(
    location_id = "MW-1",
    analysis_result = 0.005
  )

  file <- tempfile(
    fileext = ".xlsx"
  )

  export_data(
    df,
    file = file
  )

  expect_true(
    file.exists(file)
  )

  expect_equal(
    openxlsx::getSheetNames(file),
    "Data"
  )
})


test_that("existing files are protected", {
  skip_if_not_installed("readr")

  df <- tibble::tibble(
    analysis_result = 0.005
  )

  file <- tempfile(
    fileext = ".csv"
  )

  writeLines(
    "existing content",
    file
  )

  expect_error(
    export_data(
      df,
      file = file,
      overwrite = FALSE
    ),
    "already exists"
  )

  expect_equal(
    readLines(file),
    "existing content"
  )
})

test_that("export_data supports default tidy CSV export", {
  skip_if_not_installed("readr")

  gw <- .make_export_fixture()

  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)

  export_data(
    gw,
    file = file
  )

  expect_true(file.exists(file))

  actual <- readr::read_csv(
    file,
    show_col_types = FALSE
  )

  expect_equal(
    nrow(actual),
    nrow(gw)
  )
})


test_that("consistent columns require a wide Excel export", {
  gw <- .make_export_fixture()

  file <- tempfile(fileext = ".csv")

  expect_error(
    export_data(
      gw,
      file = file,
      consistent_columns = TRUE
    ),
    "requires"
  )
})
test_that("export_wells filters using mapped analyte names", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture()

  file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(file), add = TRUE)

  export_wells(
    gw,
    file = file,
    wells = "MW-1",
    analytes = "Arsenic, dissolved",
    include_sample_id = TRUE
  )

  expect_identical(
    openxlsx::getSheetNames(file),
    "MW-1"
  )

  actual <- openxlsx::read.xlsx(
    file,
    sheet = "MW-1",
    detectDates = TRUE,
    sep.names = " "
  )

  expect_true(
    "As, dissolved (ug/L)" %in% names(actual)
  )

  expect_false(
    "As, total (ug/L)" %in% names(actual)
  )

  expect_false(
    "B, total (ug/L)" %in% names(actual)
  )
})

test_that("export_wells validates filter vectors", {
  gw <- .make_export_fixture()

  expect_error(
    export_wells(
      gw,
      file = tempfile(fileext = ".xlsx"),
      wells = c("MW-1", NA_character_)
    ),
    "`wells` must be"
  )

  expect_error(
    export_wells(
      gw,
      file = tempfile(fileext = ".xlsx"),
      analytes = character()
    ),
    "`analytes` must be"
  )
})
test_that("export identifier columns use presentation labels", {
  gw <- .make_export_fixture()

  prepared <- prepare_export(
    gw,
    layout = "wide",
    include_sample_id = TRUE
  )

  result <- .format_export_columns(
    prepared,
    schema = gw
  )

  expect_true(
    all(
      c(
        "Location ID",
        "Sample Date",
        "Lab ID"
      ) %in%
        names(result)
    )
  )

  expect_false(
    any(
      c(
        "location_id",
        "sample_date",
        "lab_id"
      ) %in%
        names(result)
    )
  )
})

test_that("Excel export uses presentation-ready identifier headers", {
  skip_if_not_installed("openxlsx")

  gw <- .make_export_fixture()

  file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(file), add = TRUE)

  export_wells(
    gw,
    file = file,
    include_sample_id = TRUE
  )

  actual <- openxlsx::read.xlsx(
    file,
    sheet = "MW-1",
    detectDates = TRUE,
    sep.names = " "
  )

  expect_true(
    all(
      c(
        "Location ID",
        "Sample Date",
        "Lab ID"
      ) %in%
        names(actual)
    )
  )
})
