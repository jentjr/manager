# Convert standardized analytes to milliequivalents per liter

Converts standardized analytical concentrations to milliequivalents per
liter (meq/L) using analyte-specific conversion factors stored in
\[analyte_tbl\].

## Usage

``` r
convert_analytes_to_meq(
  df,
  analyte_col = ".analyte_id",
  value_col = ".analysis_result",
  unit_col = ".analysis_unit",
  value_out_col = ".analysis_result_meq",
  unit_out_col = ".analysis_unit_meq"
)
```

## Arguments

- df:

  Data frame containing analytical results.

- analyte_col:

  Character string identifying the canonical analyte column. Default is
  \`"analyte"\`.

- value_col:

  Character string identifying the analytical concentration column.
  Default is \`".analysis_result"\`.

- unit_col:

  Character string identifying the reporting unit column. Default is
  \`".analysis_unit"\`.

- value_out_col:

  Character string identifying the output meq concentration column.
  Default is \`"analysis_result_meq"\`.

- unit_out_col:

  Character string identifying the output meq reporting unit column.
  Default is \`"default_unit_meq"\`.

## Value

A data frame containing all original columns plus:

- analysis_result_meq:

  Concentration expressed as meq/L.

- default_unit_meq:

  Reporting unit, always \`"meq/L"\` for supported analytes.

## Details

For env_schema objects, analytical concentrations are standardized
during schema construction. This function converts those standardized
concentrations to meq/L.

The function validates that analytes eligible for milliequivalent
conversion are reported in their expected standard unit.

Conversion factors are obtained from
\[\`.get_meq_conversion_factors()\`\].

The function validates that all convertible analytes are reported in
their expected standard unit before conversion.

Only analytes with a defined \`meq_factor\` in \[analyte_tbl\] are
converted.

Unsupported analytes receive \`NA_real\_\` in the output concentration
column.

## Workflow

The following workflows are equivalent:

    df |>
      convert_analytes_to_meq()

## Validation

The function validates:

- required columns exist;

- analytes eligible for meq conversion are reported in the expected
  standard unit;

- analyte metadata are internally consistent.

## Notes

Milliequivalent concentrations are commonly used in hydrogeochemical
calculations and visualizations, including:

- Piper diagrams;

- Durov diagrams;

- Stiff diagrams;

- Schoeller diagrams;

- charge-balance calculations; and

- sodium adsorption ratio (SAR) calculations.

## See also

\[piper_plot()\], \[durov_plot()\], \[stiff_plot()\],
\[schoeller_plot()\], \[charge_balance()\]

## Examples

``` r
gw |>
  convert_analytes_to_meq()
#> # A tibble: 5,878 × 51
#>    location_id param_name    sample_date analysis_result default_unit lt_measure
#>  * <chr>       <chr>         <date>                <dbl> <chr>        <chr>     
#>  1 MW-2        Magnesium, d… 2008-10-28            36.3  mg/L         NA        
#>  2 MW-2        Sodium, diss… 2008-10-28            18.9  mg/L         NA        
#>  3 MW-2        Potassium, d… 2008-10-28             0.5  mg/L         NA        
#>  4 MW-2        Chloride, to… 2008-10-28            24.9  mg/L         NA        
#>  5 MW-2        Sulfate, tot… 2008-10-28           170    mg/L         NA        
#>  6 MW-2        Fluoride, to… 2008-10-28             0.29 mg/L         NA        
#>  7 MW-2        Arsenic, dis… 2008-10-28             1.9  ug/L         NA        
#>  8 MW-2        Barium, diss… 2008-10-28           107    ug/L         NA        
#>  9 MW-2        Beryllium, d… 2008-10-28             0.5  ug/L         <         
#> 10 MW-2        Boron, disso… 2008-10-28             2.34 mg/L         NA        
#> # ℹ 5,868 more rows
#> # ℹ 45 more variables: .analysis_result <dbl>, .analysis_unit <chr>,
#> #   .censored <lgl>, .source_analyte <chr>, .normalized_input <chr>,
#> #   .analyte <chr>, .analyte_id <chr>, .normalized_analyte <chr>,
#> #   .fraction <chr>, .is_known_analyte <lgl>, .result_type <chr>,
#> #   .detected <lgl>, .estimated <lgl>, .rejected <lgl>, .usable <lgl>,
#> #   .original_lab_result <dbl>, .analysis_method <chr>, …
```
