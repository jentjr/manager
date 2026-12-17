# Compare Analytical Results Among Groups

Performs multiple-group statistical comparisons on environmental
analytical results.

## Usage

``` r
compare_groups(df, ...)

# S3 method for class 'data.frame'
compare_groups(
  df,
  location_id = "location_id",
  param_name = "param_name",
  sample_date = "sample_date",
  analysis_result = "analysis_result",
  default_unit = "default_unit",
  compare = location_id,
  censored_col = NULL,
  keep_data_object = FALSE,
  ...
)

# S3 method for class 'grouped_df'
compare_groups(df, ...)

# S3 method for class 'env_schema'
compare_groups(
  df,
  compare = NULL,
  result_col = NULL,
  censored_col = NULL,
  method = "auto",
  keep_data_object = FALSE,
  ...
)

anova_test(df, ...)

# S3 method for class 'data.frame'
anova_test(
  df,
  location = "location_id",
  analyte = "param_name",
  sample_date = "sample_date",
  result = "analysis_result",
  unit = "default_unit",
  compare = location,
  keep_data_object = FALSE,
  ...
)

# S3 method for class 'env_schema'
anova_test(
  df,
  compare = location_var(df),
  result_col = analysis_result_var(df),
  censored_col = censored_var(df),
  keep_data_object = FALSE,
  ...
)

welch_test(df, ...)

# S3 method for class 'data.frame'
welch_test(
  df,
  location = "location_id",
  analyte = "param_name",
  sample_date = "sample_date",
  result = "analysis_result",
  unit = "default_unit",
  compare = location,
  keep_data_object = FALSE,
  ...
)

# S3 method for class 'env_schema'
welch_test(
  df,
  compare = location_var(df),
  result_col = analysis_result_var(df),
  censored_col = censored_var(df),
  keep_data_object = FALSE,
  ...
)

kruskal_test(df, ...)

# S3 method for class 'data.frame'
kruskal_test(
  df,
  location = "location_id",
  analyte = "param_name",
  sample_date = "sample_date",
  result = "analysis_result",
  unit = "default_unit",
  compare = location,
  keep_data_object = FALSE,
  ...
)

# S3 method for class 'env_schema'
kruskal_test(
  df,
  compare = location_var(df),
  result_col = analysis_result_var(df),
  censored_col = censored_var(df),
  keep_data_object = FALSE,
  ...
)
```

## Arguments

- df:

  A data frame or \`env_schema\` object.

- ...:

  Additional arguments passed to methods.

- compare:

  Character column name identifying the grouping factor to compare.

- keep_data_object:

  Logical indicating whether the complete statistical test object should
  be retained in the returned output.

- result_col:

  Analytical result column.

- variance_alpha:

  Significance level used by Levene's test to determine whether group
  variances are considered unequal. Defaults to \`0.05\`.

- levene_center:

  Centering method for Levene's test. \`"median"\` performs the
  Brown-Forsythe version and is the default. \`"mean"\` performs the
  classical mean-centered version.

## Value

A tibble containing one row per comparison group.

The returned table includes:

- comparison_method:

  Statistical procedure used.

- statistic:

  Test statistic returned by the selected procedure.

- p_value:

  P-value associated with the test statistic.

- test:

  Full statistical test object when \`keep_data_object = TRUE\`.

## Details

\`compare_groups()\` automatically selects a recommended comparison
procedure using \[derive_decision()\] and \[statistical_decision()\].

Recommended methods are based primarily on the degree of censoring:

- \`anova\` for low-censoring datasets

- \`censored nonparametric\` for datasets with moderate or high
  censoring

- \`insufficient_data\` when too few observations are available

Explicit alternatives are available through:

- \[anova_test()\]

- \[welch_test()\]

- \[kruskal_test()\]

- censored-data comparison procedures (\`cenperm2\`, \`cenanova\`)

Existing grouping created with \[dplyr::group_by()\] is respected.
Comparisons are performed independently within each grouping level.

For ungrouped \`env_schema\` objects, comparisons are performed
separately for each analyte and analysis unit.

Automatic method selection follows the active \[statistical_decision()\]
framework.

Under the default EPA-style profile:

|  |  |  |  |
|----|----|----|----|
| Condition | Additional criteria | Recommendation | Method |
| \<15% censored | Sufficient observations and detects | Parametric comparison | ANOVA |
| 15-90% censored | Sufficient observations and detects | Censored-data comparison | censored_nonparametric |
| \>=90% censored | Not applicable | Insufficient information | No comparison |
| Too few observations or detects | Not applicable | Insufficient information | No comparison |

Comparisons require at least two distinct comparison groups.

If the comparison variable contains only one level, test statistics and
p-values are returned as \`NA\`.

The comparison variable cannot also be an active grouping variable.

Existing grouping controls the strata within which comparisons are
performed.

For example:

    gw |>
      dplyr::group_by(param_name) |>
      compare_groups(compare = "location_id")

compares locations separately within each analyte.

    gw |>
      dplyr::group_by(well_class) |>
      compare_groups(compare = "location_id")

compares locations separately within each well classification.

Under the default EPA-style guidance profile, \`compare_groups()\`
recommends classical ANOVA for low-censored datasets and censored-data
nonparametric comparison procedures for datasets with moderate or high
censoring.

The censored-data recommendation is implemented using \`cenperm2()\` for
two-group comparisons and \`cenanova()\` for comparisons involving three
or more groups.

Explicit method-selection functions are available for users who wish to
override the automatic recommendation framework:

- \[anova_test()\]

- \[welch_test()\]

- \[kruskal_test()\]

## ANOVA Method

\`anova_test()\` performs a classical one-way analysis of variance using
\[stats::aov()\].

This method assumes:

- approximately normal residuals

- homogeneous variances among groups

- independent observations

This function bypasses automatic method selection and always performs
ANOVA.

## Welch Method

\`welch_test()\` performs Welch's unequal-variance analysis of variance
using \[stats::oneway.test()\].

Welch's ANOVA relaxes the equal-variance assumption required by
classical ANOVA and is provided as an explicit analyst override.

This method is not selected automatically by \[compare_groups()\].

## Kruskal-Wallis Method

\`kruskal_test()\` performs a Kruskal-Wallis rank-sum test using
\[stats::kruskal.test()\].

This nonparametric method is appropriate when normality or variance
assumptions are not satisfied and is commonly recommended for datasets
with moderate or extensive censoring.

This function bypasses automatic method selection and always performs a
Kruskal-Wallis comparison.

## See also

\[statistical_decision()\], \[derive_decision()\], \[anova_test()\],
\[welch_test()\], \[kruskal_test()\]

## Examples

``` r
compare_groups(
  gw,
  compare = "location_id"
)













#> Warning: There were 7 warnings in `dplyr::mutate()`.
#> The first warning was:
#> ℹ In argument: `test = purrr::pmap(...)`.
#> ℹ In group 13: `param_name = "Cobalt, Dis"`, `.analysis_unit = "ug/L"`.
#> Caused by warning in `RET$pfunction()`:
#> ! Completion with error > abseps
#> ℹ Run dplyr::last_dplyr_warnings() to see the 6 remaining warnings.
#> # A tibble: 49 × 5
#>    param_name           .analysis_unit comparison_method     statistic   p_value
#>    <chr>                <chr>          <chr>                     <dbl>     <dbl>
#>  1 Magnesium, dissolved mg/L           anova                      19.8  2.71e-18
#>  2 Sodium, dissolved    mg/L           anova                      45.5  4.70e-33
#>  3 Potassium, dissolved mg/L           anova                      58.2  2.21e-38
#>  4 Chloride, total      mg/L           anova                      45.2  5.25e-33
#>  5 Sulfate, total       mg/L           anova                     145.   5.47e-61
#>  6 Fluoride, total      mg/L           censored_nonparametr…      41.9  5.43e- 7
#>  7 Arsenic, dissolved   ug/L           censored_nonparametr…     276.   6.73e-56
#>  8 Barium, dissolved    ug/L           anova                      82.8  1.28e-46
#>  9 Beryllium, dissolved ug/L           insufficient_data          NA   NA       
#> 10 Boron, dissolved     ug/L           anova                     119.   9.03e-56
#> # ℹ 39 more rows

anova_test(
  gw,
  compare = "location_id"
)
#> Warning: essentially perfect fit for '1': summary may be unreliable
#> Warning: essentially perfect fit for '1': summary may be unreliable
#> # A tibble: 49 × 5
#>    param_name           .analysis_unit comparison_method statistic   p_value
#>    <chr>                <chr>          <chr>                 <dbl>     <dbl>
#>  1 Magnesium, dissolved mg/L           anova              19.8     2.71 e-18
#>  2 Sodium, dissolved    mg/L           anova              45.5     4.70 e-33
#>  3 Potassium, dissolved mg/L           anova              58.2     2.21 e-38
#>  4 Chloride, total      mg/L           anova              45.2     5.25 e-33
#>  5 Sulfate, total       mg/L           anova             145.      5.47 e-61
#>  6 Fluoride, total      mg/L           anova               1.08    3.77 e- 1
#>  7 Arsenic, dissolved   ug/L           anova              24.0     2.83 e-21
#>  8 Barium, dissolved    ug/L           anova              82.8     1.28 e-46
#>  9 Beryllium, dissolved ug/L           anova               0.00605 1.000e+ 0
#> 10 Boron, dissolved     ug/L           anova             119.      9.03 e-56
#> # ℹ 39 more rows

welch_test(
  gw,
  compare = "location_id"
)
#> # A tibble: 49 × 5
#>    param_name           .analysis_unit comparison_method statistic   p_value
#>    <chr>                <chr>          <chr>                 <dbl>     <dbl>
#>  1 Magnesium, dissolved mg/L           welch              88.5     1.63 e-28
#>  2 Sodium, dissolved    mg/L           welch             211.      4.41 e-39
#>  3 Potassium, dissolved mg/L           welch             143.      3.89 e-33
#>  4 Chloride, total      mg/L           welch             144.      1.32 e-34
#>  5 Sulfate, total       mg/L           welch             660.      1.69 e-52
#>  6 Fluoride, total      mg/L           welch               0.803   5.88 e- 1
#>  7 Arsenic, dissolved   ug/L           welch              21.8     2.91 e-14
#>  8 Barium, dissolved    ug/L           welch             223.      4.85 e-38
#>  9 Beryllium, dissolved ug/L           welch               0.00545 1.000e+ 0
#> 10 Boron, dissolved     ug/L           welch             275.      1.17 e-39
#> # ℹ 39 more rows

kruskal_test(
  gw,
  compare = "location_id"
)
#> # A tibble: 49 × 5
#>    param_name           .analysis_unit comparison_method statistic   p_value
#>    <chr>                <chr>          <chr>                 <dbl>     <dbl>
#>  1 Magnesium, dissolved mg/L           kruskal             75.1    1.38 e-13
#>  2 Sodium, dissolved    mg/L           kruskal            113.     2.77 e-21
#>  3 Potassium, dissolved mg/L           kruskal            110.     8.74 e-21
#>  4 Chloride, total      mg/L           kruskal            100.     8.53 e-19
#>  5 Sulfate, total       mg/L           kruskal            121.     4.11 e-23
#>  6 Fluoride, total      mg/L           kruskal             40.3    1.08 e- 6
#>  7 Arsenic, dissolved   ug/L           kruskal             90.8    8.60 e-17
#>  8 Barium, dissolved    ug/L           kruskal            106.     6.21 e-20
#>  9 Beryllium, dissolved ug/L           kruskal              0.0445 1.000e+ 0
#> 10 Boron, dissolved     ug/L           kruskal            128.     1.79 e-24
#> # ℹ 39 more rows

gw |>
  dplyr::group_by(param_name) |>
  compare_groups(
    compare = "location_id"
  )













#> Warning: There were 10 warnings in `dplyr::mutate()`.
#> The first warning was:
#> ℹ In argument: `test = purrr::pmap(...)`.
#> ℹ In group 4: `param_name = "Arsenic, dissolved"`.
#> Caused by warning in `RET$pfunction()`:
#> ! Completion with error > abseps
#> ℹ Run dplyr::last_dplyr_warnings() to see the 9 remaining warnings.
#> # A tibble: 49 × 4
#>    param_name           comparison_method      statistic   p_value
#>    <chr>                <chr>                      <dbl>     <dbl>
#>  1 Magnesium, dissolved anova                       19.8  2.71e-18
#>  2 Sodium, dissolved    anova                       45.5  4.70e-33
#>  3 Potassium, dissolved anova                       58.2  2.21e-38
#>  4 Chloride, total      anova                       45.2  5.25e-33
#>  5 Sulfate, total       anova                      145.   5.47e-61
#>  6 Fluoride, total      censored_nonparametric      41.9  5.43e- 7
#>  7 Arsenic, dissolved   censored_nonparametric     276.   6.73e-56
#>  8 Barium, dissolved    anova                       82.8  1.28e-46
#>  9 Beryllium, dissolved insufficient_data           NA   NA       
#> 10 Boron, dissolved     anova                      119.   9.03e-56
#> # ℹ 39 more rows

gw |>
  dplyr::group_by(well_class) |>
  compare_groups(
    compare = "location_id"
  )
#> Error in dplyr::group_by(tibble::as_tibble(.data), ..., .add = .add, .drop = .drop): Must group by variables found in `.data`.
#> ✖ Column `well_class` is not found.
```
