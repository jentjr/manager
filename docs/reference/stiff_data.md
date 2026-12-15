# Stiff Diagram Coordinates

Creates Stiff-diagram polygon coordinates from major-ion chemistry.

## Usage

``` r
stiff_data(df, ...)

# S3 method for class 'data.frame'
stiff_data(df, location, analyte, result, unit, sample_date, ...)

# S3 method for class 'env_schema'
stiff_data(df, scale_analyte = NULL, ...)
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

- scale_analyte:

  Optional analyte used to scale polygon fill.

## Value

A data frame containing Stiff-diagram polygon vertices.

## Details

\`stiff_data()\` is an S3 generic that supports both raw data frames and
\`env_schema\` objects.

Major-ion chemistry is converted to milliequivalent concentrations and
transformed into Stiff-diagram polygon coordinates.

Unlike most geochemical summary functions, multiple rows are returned
for each sample because each location/date combination is expanded into
a sequence of polygon vertices.

## Output Variables

Returned variables include:

- \`vertex\`

- \`ion\`

- \`stiff_x\`

- \`stiff_y\`

- \`label_side\`

When \`scale_analyte\` is supplied, a \`scale_value\` column is also
returned.

## Examples

``` r
data(gw)

stiff_data(gw)
#> Warning: 2 sample(s) contained insufficient major-ion chemistry.
#> # A tibble: 1,036 × 7
#>    location_id sample_date vertex ion    stiff_x stiff_y label_side
#>    <chr>       <date>       <int> <chr>    <dbl>   <dbl> <chr>     
#>  1 MW-1        2007-12-20       1 Na + K  -0.862       3 left      
#>  2 MW-1        2007-12-20       2 Ca      -3.23        2 left      
#>  3 MW-1        2007-12-20       3 Mg      -1.73        1 left      
#>  4 MW-1        2007-12-20       4 SO[4]    1.06        1 right     
#>  5 MW-1        2007-12-20       5 HCO[3]   2.93        2 right     
#>  6 MW-1        2007-12-20       6 Cl       0.846       3 right     
#>  7 MW-1        2007-12-20       7 Na + K  -0.862       3 left      
#>  8 MW-1        2008-02-20       1 Na + K  -0.695       3 left      
#>  9 MW-1        2008-02-20       2 Ca      -3.56        2 left      
#> 10 MW-1        2008-02-20       3 Mg      -1.62        1 left      
#> # ℹ 1,026 more rows
```
