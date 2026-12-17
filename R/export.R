#' Export Environmental Data
#'
#' Exports environmental monitoring data to CSV or Excel.
#'
#' @param data Data frame or env_schema.
#' @param file Output file path.
#' @param format Optional file format.
#' @param layout Export layout.
#' @param result_col Result column.
#' @param sheets Optional Excel worksheet grouping column.
#' @param analyte_labels Analyte label style.
#' @param value_format Numeric or display values.
#' @param include_sample_id Include sample identifiers.
#' @param consistent_columns Logical. If TRUE, all worksheets
#'    contain the same analyte columns in the same order.
#'    Analytes not measured at a location are represented by missing values.
#'    Default is FALSE.
#' @param duplicate Duplicate handling.
#' @param overwrite Overwrite an existing file.
#' @param ... Additional arguments.
#'
#' @return Invisibly returns the output path.
#'
#' @export
export_data <- function(
  data,
  file,
  ...
) {
  UseMethod("export_data")
}


#' @rdname export_data
#'
#' @export
export_data.env_schema <- function(
  data,
  file,
  format = NULL,
  layout = "tidy",
  result_col = ".analysis_result",
  sheets = NULL,
  analyte_labels = "short",
  value_format = "numeric",
  include_sample_id = FALSE,
  consistent_columns = FALSE,
  duplicate = "error",
  overwrite = FALSE
) {
  validate_env_schema(data)

  .check_flag(
    overwrite,
    "overwrite"
  )

  .check_flag(
    consistent_columns,
    "consistent_columns"
  )

  if (consistent_columns) {
    if (
      !identical(layout, "wide") ||
        is.null(sheets)
    ) {
      rlang::abort(
        paste(
          "`consistent_columns = TRUE` requires",
          "`layout = 'wide'` and a worksheet grouping column."
        )
      )
    }
  }

  format <- .resolve_export_format(
    file,
    format
  )

  if (
    !is.null(sheets) &&
      format != "xlsx"
  ) {
    rlang::abort(
      "`sheets` is only supported for Excel exports."
    )
  }

  sheet_data <- NULL

  if (!is.null(sheets)) {
    if (identical(sheets, "location_id")) {
      sheets <- location_var(data)
    }

    .validate_required_cols(
      data,
      sheets
    )

    if (length(sheets) != 1L) {
      rlang::abort(
        "`sheets` must identify one column."
      )
    }

    sheet_data <- split(
      tibble::as_tibble(data),
      data[[sheets]],
      drop = TRUE
    )

    sheet_data <- lapply(
      sheet_data,
      function(x) {
        restore_env_schema(
          x,
          data
        )
      }
    )

    tables <- lapply(
      sheet_data,
      prepare_export,
      layout = layout,
      result_col = result_col,
      analyte_labels = analyte_labels,
      value_format = value_format,
      include_sample_id = include_sample_id,
      duplicate = duplicate
    )

    if (consistent_columns) {
      # Prepare the complete dataset to establish
      # the canonical column order.

      full_table <- prepare_export(
        data,
        layout = layout,
        result_col = result_col,
        analyte_labels = analyte_labels,
        value_format = value_format,
        include_sample_id = include_sample_id,
        duplicate = duplicate
      )

      tables <- .align_export_columns(
        tables,
        columns = names(full_table)
      )
    }

    # Apply presentation labels.
    tables <- lapply(
      tables,
      .format_export_columns,
      schema = data
    )

    return(
      .write_export_xlsx(
        tables,
        file = file,
        overwrite = overwrite
      )
    )
  }

  table <- prepare_export(
    data,
    layout = layout,
    result_col = result_col,
    analyte_labels = analyte_labels,
    value_format = value_format,
    include_sample_id = include_sample_id,
    duplicate = duplicate
  )

  if (format == "csv") {
    return(
      .write_export_csv(
        table,
        file,
        overwrite
      )
    )
  }

  table <- .format_export_columns(
    table,
    schema = data
  )

  .write_export_xlsx(
    list(Data = table),
    file,
    overwrite
  )
}


#' @rdname export_data
#'
#' @export
export_data.data.frame <- function(
  data,
  file,
  format = NULL,
  layout = "tidy",
  sheets = NULL,
  overwrite = FALSE,
  ...
) {
  .check_flag(
    overwrite,
    "overwrite"
  )

  format <- .resolve_export_format(
    file,
    format
  )

  table <- prepare_export(
    data,
    layout = layout
  )

  if (format == "csv") {
    if (!is.null(sheets)) {
      rlang::abort(
        "`sheets` is not supported for CSV."
      )
    }

    return(
      .write_export_csv(
        table,
        file,
        overwrite
      )
    )
  }

  if (is.null(sheets)) {
    tables <- list(Data = table)
  } else {
    .validate_required_cols(
      table,
      sheets
    )

    tables <- split(
      table,
      table[[sheets]],
      drop = TRUE
    )
  }

  .write_export_xlsx(
    tables,
    file,
    overwrite
  )
}

#' Export Groundwater Monitoring Wells
#'
#' Creates an Excel workbook with one worksheet
#' per monitoring location.
#'
#' @param data env_schema object.
#' @param file Output Excel file.
#' @param wells Optional monitoring locations.
#' @param analytes Optional analyte identifiers.
#' @param result_col Analytical result column.
#' @param value_format Numeric or display.
#' @param consistent_columns Logical. If TRUE, all worksheets
#'    contain the same analyte columns in the same order.
#'    Analytes not measured at a location are represented by missing values.
#'    Default is TRUE.
#' @param analyte_labels Analyte label style.
#' @param include_sample_id Include sample identifier.
#' @param duplicate Duplicate handling.
#' @param overwrite Overwrite existing file.
#'
#' @return Invisibly returns the output path.
#'
#' @export
export_wells <- function(
  data,
  file,
  wells = NULL,
  analytes = NULL,
  result_col = ".analysis_result",
  value_format = "numeric",
  consistent_columns = TRUE,
  analyte_labels = "short",
  include_sample_id = FALSE,
  duplicate = "error",
  overwrite = FALSE
) {
  validate_env_schema(data)

  .validate_export_filter(wells, "wells")
  .validate_export_filter(analytes, "analytes")

  location_col <- location_var(data)
  analyte_col <- analyte_var(data)

  if (!is.null(wells)) {
    data <- data |>
      dplyr::filter(
        .data[[location_col]] %in% wells
      )
  }

  if (!is.null(analytes)) {
    data <- data |>
      dplyr::filter(
        .data[[analyte_col]] %in% analytes
      )
  }

  if (nrow(data) == 0L) {
    rlang::abort(
      "No analytical results match the requested filters."
    )
  }

  export_data(
    data = data,
    file = file,
    layout = "wide",
    sheets = location_col,
    result_col = result_col,
    value_format = value_format,
    analyte_labels = analyte_labels,
    include_sample_id = include_sample_id,
    consistent_columns = consistent_columns,
    duplicate = duplicate,
    overwrite = overwrite
  )
}

#' Export Sampling Event Summary
#'
#' Exports an analyte-by-location sampling-event summary.
#'
#' @param data An env_schema object.
#' @param file Output file.
#' @param start Start date.
#' @param end End date.
#' @param result_col Analytical result column.
#' @param value_format Numeric or display.
#' @param analyte_labels Analyte label style.
#' @param include_sample_dates Include sampling-date metadata.
#' @param duplicate Duplicate handling.
#' @param overwrite Overwrite existing file.
#'
#' @return Invisibly returns the output path.
#'
#' @export
export_event <- function(
  data,
  file,
  start,
  end,
  result_col = ".analysis_result",
  value_format = "display",
  analyte_labels = "short",
  include_sample_dates = TRUE,
  duplicate = "error",
  overwrite = FALSE
) {
  validate_env_schema(data)

  .check_flag(
    include_sample_dates,
    "include_sample_dates"
  )

  start <- as.Date(start)
  end <- as.Date(end)

  if (
    length(start) != 1L ||
      length(end) != 1L ||
      is.na(start) ||
      is.na(end) ||
      start > end
  ) {
    rlang::abort(
      "`start` and `end` must define a valid date range."
    )
  }

  date_col <- sample_date_var(data)

  data <- data |>
    dplyr::filter(
      .data[[date_col]] >= start,
      .data[[date_col]] <= end
    )

  if (nrow(data) == 0L) {
    rlang::abort(
      "No sampling results found in the requested date range."
    )
  }

  prepared <- .prepare_event_export(
    data,
    result_col = result_col,
    value_format = value_format,
    analyte_labels = analyte_labels,
    duplicate = duplicate
  )

  format <- .resolve_export_format(
    file
  )

  if (format == "csv") {
    csv_data <- .prepare_event_csv(
      prepared,
      include_sample_dates = include_sample_dates
    )

    return(
      .write_export_csv(
        csv_data,
        file,
        overwrite
      )
    )
  }

  .write_event_xlsx(
    prepared,
    file = file,
    include_sample_dates = include_sample_dates,
    overwrite = overwrite
  )
}

#' Prepare Environmental Data for Export
#'
#' Creates reporting-ready tables from environmental
#' monitoring data without writing files.
#'
#' @param data Data frame or env_schema.
#' @param ... Additional arguments.
#'
#' @return A tibble.
#'
#' @export
prepare_export <- function(data, ...) {
  UseMethod("prepare_export")
}


#' @rdname prepare_export
#'
#' @param layout Export layout.
#' @param result_col Analytical result column.
#' @param analyte_labels Analyte label style.
#' @param value_format Numeric or display values.
#' @param include_sample_id Include sample identifiers.
#' @param duplicate Duplicate handling.
#'
#' @export
prepare_export.env_schema <- function(
  data,
  layout = "tidy",
  result_col = ".analysis_result",
  analyte_labels = "short",
  value_format = "numeric",
  include_sample_id = FALSE,
  duplicate = "error"
) {
  validate_env_schema(data)

  .validate_choice(
    layout,
    c(
      "tidy",
      "wide",
      "analytes_by_location"
    ),
    "layout"
  )

  .validate_choice(
    analyte_labels,
    c("short", "full", "source"),
    "analyte_labels"
  )

  .validate_choice(
    value_format,
    c("numeric", "display"),
    "value_format"
  )

  .validate_choice(
    duplicate,
    c("error", "first", "last"),
    "duplicate"
  )

  .check_flag(
    include_sample_id,
    "include_sample_id"
  )

  if (
    value_format == "display" &&
      !identical(
        result_col,
        ".analysis_result"
      )
  ) {
    rlang::abort(
      paste(
        "`value_format = 'display'` cannot be combined",
        "with a custom `result_col`."
      )
    )
  }

  value_col <- if (value_format == "display") {
    ".display_result"
  } else {
    result_col
  }

  .validate_required_cols(
    data,
    value_col
  )

  if (
    value_format == "numeric" &&
      !is.numeric(data[[value_col]])
  ) {
    rlang::abort(
      "`result_col` must identify a numeric column."
    )
  }

  location_col <- location_var(data)
  date_col <- sample_date_var(data)
  analyte_col <- analyte_var(data)

  label_col <- switch(
    analyte_labels,
    short = ".short_analyte_label",
    full = ".analyte_label",
    source = analyte_col
  )

  if (
    analyte_labels == "short" &&
      !label_col %in% names(data)
  ) {
    label_col <- ".analyte_label"
  }

  .validate_required_cols(
    data,
    c(
      location_col,
      date_col,
      label_col
    )
  )

  sample_col <- NULL

  if (include_sample_id) {
    sample_col <- sample_id_var(data)

    if (is.null(sample_col)) {
      rlang::abort(
        "No sample identifier is mapped in env_schema."
      )
    }

    .validate_required_cols(
      data,
      sample_col
    )
  }

  if (layout == "tidy") {
    return(
      tibble::as_tibble(data) |>
        dplyr::ungroup()
    )
  }

  if (layout == "wide") {
    id_cols <- c(
      location_col,
      date_col,
      sample_col
    )

    return(
      .to_wide_core(
        df = data,
        id_cols = id_cols,
        names_from = label_col,
        values_from = value_col,
        duplicate = duplicate
      )
    )
  }

  # Analytes by location
  #
  # The location/analyte combination must identify
  # a single analytical result.

  .to_wide_core(
    df = data,
    id_cols = label_col,
    names_from = location_col,
    values_from = value_col,
    duplicate = duplicate
  )
}


#' @rdname prepare_export
#'
#' @export
prepare_export.data.frame <- function(
  data,
  layout = "tidy",
  ...
) {
  if (!identical(layout, "tidy")) {
    rlang::abort(
      paste(
        "Schema-aware layouts require an env_schema object.",
        "Convert the data using env_schema() first."
      )
    )
  }

  tibble::as_tibble(data)
}

#' @keywords internal
.resolve_export_format <- function(
  file,
  format = NULL
) {
  if (
    !is.character(file) ||
      length(file) != 1L ||
      is.na(file) ||
      !nzchar(file)
  ) {
    rlang::abort(
      "`file` must be one non-empty file path."
    )
  }

  extension <- tolower(
    tools::file_ext(file)
  )

  if (is.null(format)) {
    format <- extension
  }

  .validate_choice(
    format,
    c("csv", "xlsx"),
    "format"
  )

  if (!identical(format, extension)) {
    rlang::abort(
      "`format` must match the file extension."
    )
  }

  format
}


#' @keywords internal
.validate_export_path <- function(
  file,
  overwrite
) {
  .check_flag(
    overwrite,
    "overwrite"
  )

  if (
    file.exists(file) &&
      !overwrite
  ) {
    rlang::abort(
      paste0(
        "File already exists: ",
        file
      )
    )
  }

  directory <- dirname(file)

  if (!dir.exists(directory)) {
    rlang::abort(
      paste0(
        "Output directory does not exist: ",
        directory
      )
    )
  }

  invisible(TRUE)
}


#' @keywords internal
.write_export_csv <- function(
  data,
  file,
  overwrite = FALSE
) {
  .validate_export_path(
    file,
    overwrite
  )

  if (
    !requireNamespace(
      "readr",
      quietly = TRUE
    )
  ) {
    rlang::abort(
      "Package `readr` is required for CSV exports."
    )
  }

  readr::write_csv(
    data,
    file = file
  )

  invisible(file)
}


#' @keywords internal
.write_export_xlsx <- function(
  tables,
  file,
  overwrite = FALSE
) {
  .validate_export_path(
    file,
    overwrite
  )

  if (
    !requireNamespace(
      "openxlsx",
      quietly = TRUE
    )
  ) {
    rlang::abort(
      "Package `openxlsx` is required for Excel exports."
    )
  }

  if (length(tables) == 0L) {
    rlang::abort(
      "No tables available for export."
    )
  }

  sheet_names <- names(tables)

  if (
    is.null(sheet_names) ||
      anyNA(sheet_names) ||
      any(!nzchar(sheet_names))
  ) {
    sheet_names <- paste0(
      "Sheet",
      seq_along(tables)
    )
  }

  sheet_names <- .sanitize_sheet_names(
    sheet_names
  )

  wb <- openxlsx::createWorkbook()

  header_style <- openxlsx::createStyle(
    textDecoration = "bold",
    halign = "center",
    valign = "center",
    wrapText = TRUE,
    border = "TopBottomLeftRight"
  )

  for (i in seq_along(tables)) {
    sheet <- sheet_names[i]

    openxlsx::addWorksheet(
      wb,
      sheetName = sheet
    )

    openxlsx::writeData(
      wb,
      sheet = sheet,
      x = tables[[i]],
      headerStyle = header_style,
      borders = "all"
    )

    openxlsx::freezePane(
      wb,
      sheet = sheet,
      firstActiveRow = 2
    )

    openxlsx::setColWidths(
      wb,
      sheet = sheet,
      cols = seq_along(tables[[i]]),
      widths = "auto"
    )

    openxlsx::pageSetup(
      wb,
      sheet = sheet,
      orientation = "landscape",
      fitToWidth = TRUE
    )
  }

  openxlsx::saveWorkbook(
    wb,
    file = file,
    overwrite = overwrite
  )

  invisible(file)
}


#' @keywords internal
.sanitize_sheet_names <- function(x) {
  x <- as.character(x)

  x <- gsub(
    "[\\\\/:*?\\[\\]]",
    "_",
    x
  )

  x <- substr(
    x,
    1L,
    31L
  )

  if (anyDuplicated(tolower(x))) {
    rlang::abort(
      paste(
        "Worksheet names are not unique after",
        "Excel name sanitization."
      )
    )
  }

  x
}

#' Align Excel worksheet columns
#'
#' Ensures all worksheet tables contain the same columns
#' in the same order.
#'
#' Missing columns are filled with appropriately typed NA values.
#'
#' @param tables Named list of data frames.
#' @param columns Character vector of desired columns.
#'
#' @return Named list of aligned tibbles.
#'
#' @keywords internal
.align_export_columns <- function(
  tables,
  columns
) {
  if (
    !is.list(tables) ||
      length(tables) == 0L
  ) {
    rlang::abort(
      "`tables` must be a non-empty list."
    )
  }

  if (
    !is.character(columns) ||
      anyNA(columns) ||
      anyDuplicated(columns)
  ) {
    rlang::abort(
      "`columns` must contain unique column names."
    )
  }

  # Establish column prototypes using the existing tables.
  prototypes <- lapply(
    columns,
    function(col) {
      for (tbl in tables) {
        if (col %in% names(tbl)) {
          return(
            vctrs::vec_ptype(tbl[[col]])
          )
        }
      }

      rlang::abort(
        paste0(
          "Column not found in any worksheet: ",
          col
        )
      )
    }
  )

  names(prototypes) <- columns

  lapply(
    tables,
    function(tbl) {
      tbl <- tibble::as_tibble(tbl)

      missing_cols <- setdiff(
        columns,
        names(tbl)
      )

      for (col in missing_cols) {
        tbl[[col]] <- vctrs::vec_init(
          prototypes[[col]],
          nrow(tbl)
        )
      }

      dplyr::select(
        tbl,
        dplyr::all_of(columns)
      )
    }
  )
}

#' Prepare sampling-event summary
#'
#' Prepares analytical results and sampling-date metadata
#' for a single groundwater sampling event.
#'
#' Each location must have exactly one sampling date.
#' Duplicate analytical results are rejected by default.
#'
#' @keywords internal
.prepare_event_export <- function(
  data,
  result_col = ".analysis_result",
  value_format = "display",
  analyte_labels = "short",
  duplicate = "error"
) {
  validate_env_schema(data)

  .validate_choice(
    value_format,
    c("numeric", "display"),
    "value_format"
  )

  .validate_choice(
    analyte_labels,
    c("short", "full", "source"),
    "analyte_labels"
  )

  .validate_choice(
    duplicate,
    c("error", "first", "last"),
    "duplicate"
  )

  if (
    value_format == "display" &&
      !identical(result_col, ".analysis_result")
  ) {
    rlang::abort(
      "`value_format = 'display'` cannot be combined with a custom `result_col`."
    )
  }

  location_col <- location_var(data)

  date_col <- sample_date_var(data)

  locations <- data[[location_col]]

  if (
    anyNA(locations) ||
      any(!nzchar(trimws(locations)))
  ) {
    rlang::abort(
      "Event exports require non-missing location identifiers."
    )
  }

  label_col <- switch(
    analyte_labels,
    short = ".short_analyte_label",
    full = ".analyte_label",
    source = analyte_var(data)
  )

  if (
    analyte_labels == "short" &&
      !label_col %in% names(data)
  ) {
    label_col <- ".analyte_label"
  }

  value_col <- if (value_format == "display") {
    ".display_result"
  } else {
    result_col
  }

  .validate_required_cols(
    data,
    c(
      location_col,
      date_col,
      label_col,
      value_col
    )
  )

  if (
    value_format == "numeric" &&
      !is.numeric(data[[value_col]])
  ) {
    rlang::abort(
      "`result_col` must identify a numeric column."
    )
  }

  # ----------------------------------------------------------
  # Sampling-date validation
  # ----------------------------------------------------------

  dates <- tibble::as_tibble(data) |>
    dplyr::ungroup() |>
    dplyr::distinct(
      .data[[location_col]],
      .data[[date_col]]
    )

  if (anyNA(dates[[date_col]])) {
    rlang::abort(
      "Sampling dates cannot be missing in an event export."
    )
  }

  date_counts <- dates |>
    dplyr::count(
      .data[[location_col]],
      name = ".n_dates"
    )

  if (any(date_counts$.n_dates > 1L)) {
    cli::cli_abort(
      c(
        "Multiple sampling dates found for one or more locations.",
        "i" = "An event summary requires one sampling date per location.",
        "i" = "Filter to a single event or resolve repeated sampling dates upstream."
      )
    )
  }

  # ----------------------------------------------------------
  # Duplicate validation
  # ----------------------------------------------------------

  keys <- c(
    location_col,
    date_col,
    label_col
  )

  duplicate_keys <- tibble::as_tibble(data) |>
    dplyr::ungroup() |>
    dplyr::count(
      dplyr::across(
        dplyr::all_of(keys)
      ),
      name = ".n"
    ) |>
    dplyr::filter(
      .n > 1L
    )

  if (
    duplicate == "error" &&
      nrow(duplicate_keys) > 0L
  ) {
    cli::cli_abort(
      c(
        "Duplicate analytical results found within the sampling event.",
        "i" = "Each location, sampling date, and analyte must identify one result.",
        "i" = "Resolve duplicate measurements before exporting."
      )
    )
  }

  # ----------------------------------------------------------
  # Analytical results
  # ----------------------------------------------------------

  results <- .to_wide_core(
    df = data,
    id_cols = label_col,
    names_from = location_col,
    values_from = value_col,
    duplicate = duplicate
  )

  # ----------------------------------------------------------
  # Sampling-date metadata
  # ----------------------------------------------------------

  location_cols <- setdiff(
    names(results),
    label_col
  )

  sample_dates <- dates |>
    dplyr::rename(
      location = dplyr::all_of(location_col),
      sample_date = dplyr::all_of(date_col)
    ) |>
    dplyr::mutate(
      location = factor(
        location,
        levels = location_cols
      )
    ) |>
    dplyr::arrange(
      location
    ) |>
    dplyr::mutate(
      location = as.character(location)
    )

  list(
    results = results,
    sample_dates = sample_dates
  )
}

#' Write sampling-event workbook
#'
#' @keywords internal
.write_event_xlsx <- function(
  prepared,
  file,
  include_sample_dates = TRUE,
  overwrite = FALSE
) {
  .validate_export_path(
    file,
    overwrite
  )

  if (
    !requireNamespace(
      "openxlsx",
      quietly = TRUE
    )
  ) {
    rlang::abort(
      "Package `openxlsx` is required."
    )
  }

  wb <- openxlsx::createWorkbook()

  sheet <- "Event Summary"

  openxlsx::addWorksheet(
    wb,
    sheetName = sheet
  )

  header_style <- openxlsx::createStyle(
    textDecoration = "bold",
    halign = "center",
    valign = "center",
    wrapText = TRUE,
    border = "TopBottomLeftRight"
  )

  date_style <- openxlsx::createStyle(
    numFmt = "yyyy-mm-dd",
    halign = "center"
  )

  results <- prepared$results
  dates <- prepared$sample_dates

  start_row <- 1L

  if (include_sample_dates) {
    location_cols <- setdiff(
      names(results),
      names(results)[1]
    )

    # Match sampling dates to location columns.
    date_values <- dates$sample_date[
      match(
        location_cols,
        dates$location
      )
    ]

    if (
      length(date_values) != length(location_cols) ||
        anyNA(date_values)
    ) {
      rlang::abort(
        "Sampling dates could not be matched to all event locations."
      )
    }

    # Construct a named list before creating the tibble.
    date_list <- stats::setNames(
      as.list(date_values),
      location_cols
    )

    date_table <- tibble::as_tibble(
      date_list
    )

    date_table <- dplyr::bind_cols(
      tibble::tibble(
        Analyte = "Sample Date"
      ),
      date_table
    )

    openxlsx::writeData(
      wb,
      sheet = sheet,
      x = date_table,
      startRow = 1,
      colNames = FALSE
    )

    openxlsx::addStyle(
      wb,
      sheet = sheet,
      style = date_style,
      rows = 1,
      cols = seq_along(location_cols) + 1L,
      gridExpand = TRUE
    )

    start_row <- 3L
  }

  openxlsx::writeData(
    wb,
    sheet = sheet,
    x = results,
    startRow = start_row,
    headerStyle = header_style,
    borders = "all"
  )

  openxlsx::freezePane(
    wb,
    sheet = sheet,
    firstActiveRow = start_row + 1L,
    firstActiveCol = 2
  )

  openxlsx::setColWidths(
    wb,
    sheet = sheet,
    cols = seq_along(results),
    widths = "auto"
  )

  openxlsx::pageSetup(
    wb,
    sheet = sheet,
    orientation = "landscape",
    fitToWidth = TRUE
  )

  openxlsx::saveWorkbook(
    wb,
    file = file,
    overwrite = overwrite
  )

  invisible(file)
}

#' Prepare event summary for CSV
#'
#' @keywords internal
.prepare_event_csv <- function(
  prepared,
  include_sample_dates = TRUE
) {
  .check_flag(
    include_sample_dates,
    "include_sample_dates"
  )

  results <- prepared$results

  if (!include_sample_dates) {
    return(results)
  }

  dates <- prepared$sample_dates

  analyte_col <- names(results)[1]

  location_cols <- setdiff(
    names(results),
    analyte_col
  )

  # Convert the reporting table to character.
  out <- results |>
    dplyr::mutate(
      dplyr::across(
        dplyr::everything(),
        as.character
      )
    )

  # Build the sampling-date row.
  date_values <- dates$sample_date[
    match(
      location_cols,
      dates$location
    )
  ]

  date_row <- stats::setNames(
    as.list(
      c(
        "Sample Date",
        format(
          date_values,
          "%Y-%m-%d"
        )
      )
    ),
    names(out)
  )

  date_row <- tibble::as_tibble(
    date_row
  )

  dplyr::bind_rows(
    date_row,
    out
  )
}

#' Validate export filter values
#'
#' @keywords internal
.validate_export_filter <- function(
  x,
  name
) {
  if (is.null(x)) {
    return(invisible(TRUE))
  }

  if (
    !is.character(x) ||
      length(x) == 0L ||
      anyNA(x) ||
      any(!nzchar(trimws(x)))
  ) {
    rlang::abort(
      sprintf(
        "`%s` must be a non-empty character vector without missing values.",
        name
      )
    )
  }

  invisible(TRUE)
}

#' Format export identifier column names
#'
#' Renames schema-mapped identifier columns for presentation
#' without modifying the original env_schema object.
#'
#' @param data Prepared export table.
#' @param schema Original env_schema object.
#'
#' @return Tibble with presentation-ready column names.
#'
#' @keywords internal
.format_export_columns <- function(
  data,
  schema
) {
  validate_env_schema(schema)

  labels <- c(
    "Location ID",
    "Sample Date",
    "Lab ID"
  )

  source_cols <- c(
    location_var(schema),
    sample_date_var(schema),
    sample_id_var(schema)
  )

  valid <- !is.na(source_cols) &
    nzchar(source_cols) &
    source_cols %in% names(data)

  source_cols <- source_cols[valid]
  labels <- labels[valid]

  if (length(source_cols) == 0L) {
    return(data)
  }

  names(data)[
    match(source_cols, names(data))
  ] <- labels

  data
}
