# Major Ion Components

Calculates aggregated major-ion component concentrations for
hydrogeochemical evaluation.

## Usage

``` r
major_ions(df, ...)

# S3 method for class 'data.frame'
major_ions(df, location, analyte, result, unit, sample_date, ...)

# S3 method for class 'env_schema'
major_ions(df, ...)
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

A data frame containing one record per location and sample-date
combination.

## Details

\`major_ions()\` is an S3 generic that supports both raw data frames and
\`env_schema\` objects.

For data frames, \`major_ions()\` first converts the supplied data to an
\`env_schema\` object and then dispatches to
\[major_ions.env_schema()\].

Major-ion concentrations are calculated from analytical results
converted to milliequivalents per liter (meq/L).

## Output Variables

Returned variables include:

- \`calcium\`

- \`magnesium\`

- \`sodium\`

- \`potassium\`

- \`sodium_potassium\`

- \`chloride\`

- \`sulfate\`

- \`alkalinity\`

- \`complete_chemistry\` Logical indicator showing whether all major
  ions required for hydrochemical interpretation are available for the
  sample.

All concentrations are expressed in milliequivalents per liter (meq/L).

## Examples

``` r
data(gw)

major_ions(gw)
#> # A tibble: 150 × 11
#>    location_id sample_date calcium magnesium sodium potassium sodium_potassium
#>    <chr>       <date>        <dbl>     <dbl>  <dbl>     <dbl>            <dbl>
#>  1 MW-1        2007-12-20     3.23      1.73  0.779   0.0831             0.862
#>  2 MW-1        2008-02-20     3.56      1.62  0.609   0.0864             0.695
#>  3 MW-1        2008-04-24     5.59      2.50  0.605   0.00256            0.607
#>  4 MW-1        2008-06-18     6.04      3.13  0.492   0.0767             0.568
#>  5 MW-1        2008-08-26     6.24      3.45  0.518   0.0435             0.561
#>  6 MW-1        2008-10-28     6.49      3.66  0.474   0.0281             0.502
#>  7 MW-1        2008-12-16     5.74      3.18  0.406   0.0179             0.424
#>  8 MW-1        2009-02-25     6.29      3.49  0.439   0.0179             0.457
#>  9 MW-1        2009-04-29     5.99      3.28  0.439   0.0153             0.455
#> 10 MW-1        2009-10-21     5.69      3.14  0.478   0.0128             0.491
#> # ℹ 140 more rows
#> # ℹ 4 more variables: chloride <dbl>, sulfate <dbl>, alkalinity <dbl>,
#> #   complete_chemistry <lgl>
```
