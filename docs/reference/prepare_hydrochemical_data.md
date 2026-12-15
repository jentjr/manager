# Prepare Hydrochemistry Data

Extracts, standardizes, and converts major-ion chemistry data for
hydrogeochemical analysis.

## Usage

``` r
prepare_hydrochemical_data(df, ...)

# S3 method for class 'data.frame'
prepare_hydrochemical_data(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
)

# S3 method for class 'env_schema'
prepare_hydrochemical_data(df, ...)
```

## Arguments

- df:

  A data frame or \`env_schema\` object.

- ...:

  Additional arguments passed to methods.

- location:

  Location identifier column.

- analyte:

  Analyte column.

- result:

  Analytical result column.

- unit:

  Reporting unit column.

- sample_date:

  Sample date column.

## Value

An \`env_schema\` object containing standardized major-ion chemistry
data.

## Details

\`prepare_hydrochemical_data()\` is an S3 generic that supports both raw
data frames and \`env_schema\` objects.

For data frames, environmental column mappings must be supplied. For
\`env_schema\` objects, mapped schema fields are used automatically.

Major-ion analytes are standardized, duplicate measurements are
consolidated, and analytical results are converted to milliequivalents
per liter (meq/L).

For data frames, \`prepare_hydrochemical_data()\` first converts the
supplied data to an \`env_schema\` object using the specified column
mappings and then dispatches to
\[prepare_hydrochemical_data.env_schema()\].

\`prepare_hydrochemical_data()\` serves as the primary preprocessing
function for geochemical analyses and diagrams.

The function:

- select hydrochemical analytes;

- aggregates duplicate measurements;

- converts concentrations to milliequivalents per liter (meq/L).

Duplicate measurements within a location and sample-date combination are
averaged prior to conversion.

## Output Structure

One record is returned for each unique analyte, location, and
sample-date combination.

Analytical concentrations are available in both native units and
standardized milliequivalent units suitable for geochemical
calculations.

## Examples

``` r
data(gw)

chem <- prepare_hydrochemical_data(gw)

chem
#> # A tibble: 1,186 × 15
#>    location_id sample_date .analyte_id param_name           .original_lab_result
#>  * <chr>       <date>      <chr>       <chr>                               <dbl>
#>  1 MW-1        2007-12-20  bicarbonate Alkalinity, total (…               179   
#>  2 MW-1        2007-12-20  calcium     Calcium, dissolved                  64.7 
#>  3 MW-1        2007-12-20  chloride    Chloride, total                     30   
#>  4 MW-1        2007-12-20  fluoride    Fluoride, total                      0.2 
#>  5 MW-1        2007-12-20  magnesium   Magnesium, dissolved                21   
#>  6 MW-1        2007-12-20  potassium   Potassium, dissolved                 3.25
#>  7 MW-1        2007-12-20  sodium      Sodium, dissolved                   17.9 
#>  8 MW-1        2007-12-20  sulfate     Sulfate, total                      51   
#>  9 MW-1        2008-02-20  bicarbonate Alkalinity, total (…               137   
#> 10 MW-1        2008-02-20  calcium     Calcium, dissolved                  71.3 
#> # ℹ 1,176 more rows
#> # ℹ 10 more variables: .original_lab_unit <chr>, .analysis_result <dbl>,
#> #   .analysis_unit <chr>, .detected <lgl>, .censored <lgl>, .estimated <lgl>,
#> #   .rejected <lgl>, .usable <lgl>, .analysis_result_meq <dbl>,
#> #   .analysis_unit_meq <chr>

data(gw)

prepare_hydrochemical_data(gw)
#> # A tibble: 1,186 × 15
#>    location_id sample_date .analyte_id param_name           .original_lab_result
#>  * <chr>       <date>      <chr>       <chr>                               <dbl>
#>  1 MW-1        2007-12-20  bicarbonate Alkalinity, total (…               179   
#>  2 MW-1        2007-12-20  calcium     Calcium, dissolved                  64.7 
#>  3 MW-1        2007-12-20  chloride    Chloride, total                     30   
#>  4 MW-1        2007-12-20  fluoride    Fluoride, total                      0.2 
#>  5 MW-1        2007-12-20  magnesium   Magnesium, dissolved                21   
#>  6 MW-1        2007-12-20  potassium   Potassium, dissolved                 3.25
#>  7 MW-1        2007-12-20  sodium      Sodium, dissolved                   17.9 
#>  8 MW-1        2007-12-20  sulfate     Sulfate, total                      51   
#>  9 MW-1        2008-02-20  bicarbonate Alkalinity, total (…               137   
#> 10 MW-1        2008-02-20  calcium     Calcium, dissolved                  71.3 
#> # ℹ 1,176 more rows
#> # ℹ 10 more variables: .original_lab_unit <chr>, .analysis_result <dbl>,
#> #   .analysis_unit <chr>, .detected <lgl>, .censored <lgl>, .estimated <lgl>,
#> #   .rejected <lgl>, .usable <lgl>, .analysis_result_meq <dbl>,
#> #   .analysis_unit_meq <chr>
```
