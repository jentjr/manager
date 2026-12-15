# Piper Diagram Coordinates

Creates Piper-diagram coordinate data from major-ion chemistry.

## Usage

``` r
piper_data(df, ...)

# S3 method for class 'data.frame'
piper_data(df, location, analyte, result, unit, sample_date, ...)

# S3 method for class 'env_schema'
piper_data(
  df,
  x_cation = "calcium",
  y_cation = "magnesium",
  z_cation = c("sodium", "potassium"),
  x_anion = "chloride",
  y_anion = "bicarbonate",
  z_anion = "sulfate",
  scale_analyte = NULL,
  ...
)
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

- x_cation:

  Character vector identifying analytes representing calcium.

- y_cation:

  Character vector identifying analytes representing magnesium.

- z_cation:

  Character vector identifying analytes representing sodium and
  potassium.

- x_anion:

  Character vector identifying analytes representing chloride.

- y_anion:

  Character vector identifying analytes representing bicarbonate.

- z_anion:

  Character vector identifying analytes representing sulfate.

- scale_analyte:

  Optional canonical analyte identifier used to scale point size
  according to standardized analytical concentrations.

## Value

A data frame containing Piper plotting coordinates.

## Details

\`piper_data()\` is an S3 generic that supports both raw data frames and
\`env_schema\` objects.

Major-ion concentrations are converted to milliequivalents per liter
(meq/L), normalized to ionic percentages, and transformed into Piper
plotting coordinates.

## Output Variables

- \`cation_x\`

- \`cation_y\`

- \`anion_x\`

- \`anion_y\`

- \`diamond_x\`

- \`diamond_y\`

One row is returned for each unique location and sample-date
combination.

## Examples

``` r
data(gw)

piper_data(gw)
#> Warning: 2 sample(s) contained insufficient major-ion chemistry.
#> # A tibble: 150 × 8
#>    location_id sample_date cation_x cation_y anion_x anion_y diamond_x diamond_y
#>  * <chr>       <date>         <dbl>    <dbl>   <dbl>   <dbl>     <dbl>     <dbl>
#>  1 MW-1        2007-12-20      29.7     25.7    148.   19.0       87.1      125.
#>  2 MW-1        2008-02-20      25.6     23.9    151.   22.6       87.8      132.
#>  3 MW-1        2008-04-24      21.4     24.9    145.   27.3       84.0      133.
#>  4 MW-1        2008-06-18      21.9     27.8    148.   31.2       85.7      138.
#>  5 MW-1        2008-08-26      22.3     29.1    147.   31.5       85.4      138.
#>  6 MW-1        2008-10-28      21.9     29.8    137.    5.81      72.6      118.
#>  7 MW-1        2008-12-16      21.5     29.5    147.   29.9       84.5      138.
#>  8 MW-1        2009-02-25      21.5     29.5    140.   21.2       78.6      128.
#>  9 MW-1        2009-04-29      21.5     29.2    139.   21.4       78.1      127.
#> 10 MW-1        2009-10-21      22.1     29.2    141.   23.1       79.6      129.
#> # ℹ 140 more rows
```
