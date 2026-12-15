# Schoeller Diagram Data

Creates Schoeller-diagram plotting data from major-ion chemistry.

## Usage

``` r
schoeller_data(df, ...)

# S3 method for class 'data.frame'
schoeller_data(df, location, analyte, result, unit, sample_date, ...)

# S3 method for class 'env_schema'
schoeller_data(df, ...)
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

A tidy data frame containing Schoeller-diagram plotting data.

## Details

\`schoeller_data()\` is an S3 generic that supports both raw data frames
and \`env_schema\` objects.

For data frames, \`schoeller_data()\` first converts the supplied data
to an \`env_schema\` object and then dispatches to
\[schoeller_data.env_schema()\].

Major-ion concentrations are converted to milliequivalents per liter
(meq/L) and transformed into the categorical structure required for
Schoeller diagrams.

Sodium and potassium are combined into a single \`"Na + K"\` category
consistent with standard Schoeller-diagram conventions.

## Output Variables

Returned variables include:

- location identifier;

- sample date;

- \`schoeller_axis\`;

- \`analysis_result\`.

Schoeller axis levels are returned in the following order:

- \`Ca\`

- \`Mg\`

- \`Na + K\`

- \`Cl\`

- \`SO4\`

- \`Alk\`

The returned \`analysis_result\` values are expressed in
milliequivalents per liter (meq/L).

## Output Structure

Multiple rows are returned for each sample. Each row represents a single
Schoeller-axis category for a given location and sample date.

## Examples

``` r
data(gw)

schoeller_data(gw)
#> # A tibble: 900 × 4
#>    location_id sample_date schoeller_axis analysis_result
#>    <chr>       <date>      <ord>                    <dbl>
#>  1 MW-1        2007-12-20  Ca                       3.23 
#>  2 MW-1        2007-12-20  Mg                       1.73 
#>  3 MW-1        2007-12-20  Na + K                   0.862
#>  4 MW-1        2007-12-20  Cl                       0.846
#>  5 MW-1        2007-12-20  SO4                      1.06 
#>  6 MW-1        2007-12-20  Alk                      2.93 
#>  7 MW-1        2008-02-20  Ca                       3.56 
#>  8 MW-1        2008-02-20  Mg                       1.62 
#>  9 MW-1        2008-02-20  Na + K                   0.695
#> 10 MW-1        2008-02-20  Cl                       0.705
#> # ℹ 890 more rows
```
