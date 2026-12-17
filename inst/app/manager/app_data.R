#==============================================================================
# Database Connection
#==============================================================================

create_pool <- function() {
  dw <- config::get("datawarehouse")

  pool::dbPool(
    drv = odbc::odbc(),
    Driver = dw$driver,
    Server = dw$server,
    Database = dw$database
  )
}

#==============================================================================
# Database Tables
#==============================================================================

create_tables <- function(pool) {
  list(
    sites = tbl(pool, "SITE"),
    locations = tbl(pool, "LOCATIONS"),
    site_parameters = tbl(pool, "SITE_PARAMETERS"),
    sample_results = tbl(pool, "SAMPLE_RESULTS")
  )
}

#==============================================================================
# Base Query
#==============================================================================

create_query <- function(tbls) {
  tbls$sample_results |>
    left_join(
      tbls$site_parameters,
      by = c("SITE_ID", "STORET_CODE")
    ) |>
    left_join(
      tbls$locations,
      by = c("SITE_ID", "LOCATION_ID")
    ) |>
    left_join(
      tbls$sites,
      by = "SITE_ID"
    ) |>
    select(
      SITE_ID,
      NAME,
      LAB_ID,
      LOCATION_ID,
      PARAM_NAME,
      STORET_CODE,
      SAMPLE_DATE,
      LT_MEASURE,
      FLAGS,
      ANALYSIS_RESULT,
      DETECTION_LIMIT,
      RL,
      ACHIEVED_MDC,
      DEFAULT_UNIT,
      SHORT_NAME,
      NORTH_COORDINATE,
      EAST_COORDINATE,
      COORDINATE_REFERENCE,
      WATER_CLASS,
      LOCATION_CLASS,
      WELL_TYPE
    ) |>
    rename_with(tolower)
}

#==============================================================================
# Lookups
#==============================================================================

create_lookups <- function(tbls) {
  list(
    sites = tbls$sites |>
      distinct(NAME) |>
      pull(NAME) |>
      sort(),

    locations = tbls$locations |>
      select(LOCATION_ID) |>
      collect(),

    analytes = tbls$site_parameters |>
      select(PARAM_NAME) |>
      collect()
  )
}
