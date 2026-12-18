# ------------------------------------------------------------------------------
# Test fixture
# ------------------------------------------------------------------------------

# ============================================================
# Export Fixtures
# ============================================================

.make_export_fixture <- function() {
  df <- tibble::tibble(
    location_id = c(
      "MW-1",
      "MW-1",
      "MW-1",
      "MW-1",
      "MW-1",
      "MW-1",
      "MW-2",
      "MW-2"
    ),

    sample_date = as.Date(c(
      "2026-01-15",
      "2026-01-15",
      "2026-01-15",
      "2026-04-15",
      "2026-04-15",
      "2026-04-15",
      "2026-01-16",
      "2026-01-16"
    )),

    lab_id = c(
      "0001",
      "0001",
      "0001",
      "0002",
      "0002",
      "0002",
      "0003",
      "0003"
    ),

    param_name = c(
      "Arsenic, dissolved",
      "Arsenic, total",
      "Boron, total",

      "Arsenic, dissolved",
      "Arsenic, total",
      "Boron, total",

      "Arsenic, dissolved",
      "Arsenic, total"
    ),

    analysis_result = c(
      0.002,
      0.005,
      1.2,

      0.003,
      0.007,
      1.5,

      0.004,
      0.006
    ),

    default_unit = c(
      "mg/L",
      "mg/L",
      "mg/L",
      "mg/L",
      "mg/L",
      "mg/L",
      "mg/L",
      "mg/L"
    ),

    reporting_flag = c(
      "U",
      NA,
      NA,

      NA,
      "U",
      NA,

      "U",
      NA
    ),

    rl = c(
      0,
      0.001,
      0.1,

      0.001,
      0,
      0.1,

      0,
      0.001
    ),

    detection_limit = c(
      0.002,
      0.001,
      0.05,

      0.001,
      0.007,
      0.05,

      0.004,
      0.001
    )
  )

  env_schema(
    df,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit,
    sample_id = lab_id,
    reporting_flag = reporting_flag,
    reporting_limit = rl,
    detection_limit = detection_limit
  )
}

# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------

# Piper reference fixture
#
# Major-ion concentrations are selected to produce
# approximately 1 meq/L for each individual ion.
#
# Default Piper configuration:
#   Ca = 25%
#   Mg = 25%
#   Na + K = 50%
#
#   HCO3 = 33.33%
#   SO4 = 33.33%
#   Cl = 33.33%
#
# Optional fluoride-inclusive configuration:
#   HCO3 = 25%
#   SO4 = 25%
#   Cl + F = 50%
#
# Coordinates are checked against independently
# calculated analytical expectations.
piper_fixture <- tibble::tribble(
  ~location_id  , ~sample_date          , ~param_name , ~analysis_result ,
  ~default_unit ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Calcium"     , 20.039                , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Magnesium"   , 12.1525               , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Sodium"      , 22.9898               , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Potassium"   , 39.0983               , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Chloride"    , 35.453                , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Fluoride"    , 18.9984               , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Bicarbonate" , 61.0168               , "mg/L"      ,

  "MW-01"       , as.Date("2024-01-01") ,
  "Sulfate"     , 48.03                 , "mg/L"
)

piper_fixture_schema <- function() {
  env_schema(
    piper_fixture,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit
  )
}

piper_plot_df <- function(df = gw_piper, ...) {
  piper_plot(
    df,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit,
    ...
  )
}

piper_plot_schema <- function(df = gw_piper, ...) {
  piper_plot(
    build_schema(df),
    ...
  )
}

piper_scale_df <- function() {
  dplyr::bind_rows(
    gw_piper,

    tibble::tribble(
      ~location_id             ,
      ~sample_date             ,
      ~param_name              ,
      ~analysis_result         ,
      ~default_unit            ,

      "MW-1"                   ,
      as.Date("2020-01-01")    ,
      "Total Dissolved Solids" ,
                           250 ,
      "mg/L"                   ,

      "MW-2"                   ,
      as.Date("2020-01-01")    ,
      "Total Dissolved Solids" ,
                           325 ,
      "mg/L"
    )
  )
}

gw_piper <- tibble::tribble(
  ~location_id , ~sample_date          , ~param_name               , ~analysis_result , ~default_unit ,

  "MW-1"       , as.Date("2020-01-01") , "Calcium, dissolved"      ,               40 , "mg/L"        ,
  "MW-1"       , as.Date("2020-01-01") , "Magnesium, dissolved"    ,               12 , "mg/L"        ,
  "MW-1"       , as.Date("2020-01-01") , "Sodium, dissolved"       ,               25 , "mg/L"        ,
  "MW-1"       , as.Date("2020-01-01") , "Potassium, dissolved"    ,                3 , "mg/L"        ,
  "MW-1"       , as.Date("2020-01-01") , "Chloride, total"         ,               18 , "mg/L"        ,
  "MW-1"       , as.Date("2020-01-01") , "Sulfate, total"          ,               30 , "mg/L"        ,
  "MW-1"       , as.Date("2020-01-01") , "Alkalinity, total (lab)" ,              110 , "mg/L"        ,

  "MW-2"       , as.Date("2020-01-01") , "Calcium, dissolved"      ,               55 , "mg/L"        ,
  "MW-2"       , as.Date("2020-01-01") , "Magnesium, dissolved"    ,               14 , "mg/L"        ,
  "MW-2"       , as.Date("2020-01-01") , "Sodium, dissolved"       ,               20 , "mg/L"        ,
  "MW-2"       , as.Date("2020-01-01") , "Potassium, dissolved"    ,                2 , "mg/L"        ,
  "MW-2"       , as.Date("2020-01-01") , "Chloride, total"         ,               12 , "mg/L"        ,
  "MW-2"       , as.Date("2020-01-01") , "Sulfate, total"          ,               22 , "mg/L"        ,
  "MW-2"       , as.Date("2020-01-01") , "Alkalinity, total (lab)" ,              135 , "mg/L"
)


build_schema <- function(df = gw_piper) {
  env_schema(
    df,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit
  )
}
