test_durov <- tibble::tribble(
  ~location_id , ~sample_date          , ~param_name               , ~analysis_result , ~default_unit ,

  # --------------------------------------------------
  # Ca-HCO3
  # --------------------------------------------------
  "CA_HCO3"    , as.Date("2020-01-01") , "Calcium, dissolved"      ,              100 , "mg/L"        ,
  "CA_HCO3"    , as.Date("2020-01-01") , "Magnesium, dissolved"    ,                0 , "mg/L"        ,
  "CA_HCO3"    , as.Date("2020-01-01") , "Sodium, dissolved"       ,                0 , "mg/L"        ,
  "CA_HCO3"    , as.Date("2020-01-01") , "Potassium, dissolved"    ,                0 , "mg/L"        ,
  "CA_HCO3"    , as.Date("2020-01-01") , "Alkalinity, total (lab)" ,              100 , "mg/L"        ,
  "CA_HCO3"    , as.Date("2020-01-01") , "Sulfate, total"          ,                0 , "mg/L"        ,
  "CA_HCO3"    , as.Date("2020-01-01") , "Chloride, total"         ,                0 , "mg/L"        ,

  # --------------------------------------------------
  # Na-Cl
  # --------------------------------------------------
  "NA_CL"      , as.Date("2020-01-01") , "Calcium, dissolved"      ,                0 , "mg/L"        ,
  "NA_CL"      , as.Date("2020-01-01") , "Magnesium, dissolved"    ,                0 , "mg/L"        ,
  "NA_CL"      , as.Date("2020-01-01") , "Sodium, dissolved"       ,              100 , "mg/L"        ,
  "NA_CL"      , as.Date("2020-01-01") , "Potassium, dissolved"    ,                0 , "mg/L"        ,
  "NA_CL"      , as.Date("2020-01-01") , "Alkalinity, total (lab)" ,                0 , "mg/L"        ,
  "NA_CL"      , as.Date("2020-01-01") , "Sulfate, total"          ,                0 , "mg/L"        ,
  "NA_CL"      , as.Date("2020-01-01") , "Chloride, total"         ,              100 , "mg/L"        ,

  # --------------------------------------------------
  # Ca-Cl
  # --------------------------------------------------
  "CA_CL"      , as.Date("2020-01-01") , "Calcium, dissolved"      ,              100 , "mg/L"        ,
  "CA_CL"      , as.Date("2020-01-01") , "Magnesium, dissolved"    ,                0 , "mg/L"        ,
  "CA_CL"      , as.Date("2020-01-01") , "Sodium, dissolved"       ,                0 , "mg/L"        ,
  "CA_CL"      , as.Date("2020-01-01") , "Potassium, dissolved"    ,                0 , "mg/L"        ,
  "CA_CL"      , as.Date("2020-01-01") , "Alkalinity, total (lab)" ,                0 , "mg/L"        ,
  "CA_CL"      , as.Date("2020-01-01") , "Sulfate, total"          ,                0 , "mg/L"        ,
  "CA_CL"      , as.Date("2020-01-01") , "Chloride, total"         ,              100 , "mg/L"        ,

  # --------------------------------------------------
  # Na-HCO3
  # --------------------------------------------------
  "NA_HCO3"    , as.Date("2020-01-01") , "Calcium, dissolved"      ,                0 , "mg/L"        ,
  "NA_HCO3"    , as.Date("2020-01-01") , "Magnesium, dissolved"    ,                0 , "mg/L"        ,
  "NA_HCO3"    , as.Date("2020-01-01") , "Sodium, dissolved"       ,              100 , "mg/L"        ,
  "NA_HCO3"    , as.Date("2020-01-01") , "Potassium, dissolved"    ,                0 , "mg/L"        ,
  "NA_HCO3"    , as.Date("2020-01-01") , "Alkalinity, total (lab)" ,              100 , "mg/L"        ,
  "NA_HCO3"    , as.Date("2020-01-01") , "Sulfate, total"          ,                0 , "mg/L"        ,
  "NA_HCO3"    , as.Date("2020-01-01") , "Chloride, total"         ,                0 , "mg/L"
)

test_durov <- env_schema(
  test_durov,
  location = location_id,
  sample_date = sample_date,
  analyte = param_name,
  result = analysis_result,
  unit = default_unit
)

test_that("durov end members map correctly", {
  df <- durov_data(test_durov)
  expect_equal(df$durov_x[df$location_id == "CA_HCO3"], 0)
  expect_equal(df$durov_y[df$location_id == "CA_HCO3"], 100)
  expect_equal(df$durov_x[df$location_id == "NA_CL"], 100)
  expect_equal(df$durov_y[df$location_id == "NA_CL"], 0)
})
