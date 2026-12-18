# Convert Long Data to Wide Format

Converts environmental monitoring data from long format to wide format
using analytes as columns.

## Usage

``` r
to_wide(df, ...)

# S3 method for class 'data.frame'
to_wide(
  df,
  location_id = "location_id",
  sample_date = "sample_date",
  param_name = "param_name",
  analysis_result = "analysis_result",
  lab_id = NULL,
  duplicate = "error"
)

# S3 method for class 'env_schema'
to_wide(
  df,
  label = TRUE,
  short_name = FALSE,
  result = c("analysis", "display"),
  result_col = NULL,
  include_sample_id = FALSE,
  duplicate = "error"
)
```

## Arguments

- df:

  A data frame or env_schema object.

- ...:

  Additional arguments.

- location_id:

  Location column.

- sample_date:

  Sample date column.

- param_name:

  Analyte column.

- analysis_result:

  Result column.

- lab_id:

  Optional sample identifier column.

- duplicate:

  Duplicate handling strategy. Options include: "error", "first", or
  "last".

- label:

  Use analyte display labels.

- short_name:

  Use abbreviated analyte labels.

- result:

  Result representation.

- result_col:

  Optional result column override.

- include_sample_id:

  Include mapped sample identifier.

## Value

A tibble in wide format.

## Details

Duplicate analytical results are rejected by default.
