# Mann-Kendall Trend Test

Performs a Mann-Kendall monotonic trend test using
\[EnvStats::kendallTrendTest()\].

## Usage

``` r
kendall_trend(df, ...)

# S3 method for class 'data.frame'
kendall_trend(
  df,
  location_id = "location_id",
  param_name = "param_name",
  sample_date = "sample_date",
  analysis_result = "analysis_result",
  conf.level = 0.95
)

# S3 method for class 'env_schema'
kendall_trend(
  df,
  result_col = NULL,
  censored_col = NULL,
  conf.level = 0.95,
  ...
)
```

## Arguments

- df:

  A data frame or \`env_schema\` object.

- ...:

  Additional arguments passed to methods.

- location_id:

  Location column name.

- param_name:

  Analyte column name.

- sample_date:

  Sample date column name.

- analysis_result:

  Analytical result column name.

- conf.level:

  Confidence level for confidence interval calculations.

## Value

An object returned by \[EnvStats::kendallTrendTest()\].

The result includes:

- trend test statistics

- p-values

- Sen slope estimate

- confidence intervals when available

## Details

For \`env_schema\` objects, the standardized analytical results stored
in \`.analysis_result\` are used together with the mapped date variable.

The Mann-Kendall test is a nonparametric method commonly used to
evaluate monotonic trends in environmental monitoring data.

The test estimates the Sen slope and evaluates whether a monotonic
increasing or decreasing trend is present through time.

Confidence intervals may not be available for small sample sizes.

## env_schema Method

For \`env_schema\` objects, the test is performed using:

- the mapped date variable returned by \`date_var()\`

- standardized analytical results stored in \`.analysis_result\`

## Examples

``` r
kendall_trend(gw)
#> Warning: There were 290 nonfinite values in x : 290 NA's
#> Warning: 290 observations with NA/NaN/Inf in 'x' and 'y' removed.
#> 
#> Results of Hypothesis Test
#> --------------------------
#> 
#> Null Hypothesis:                 tau = 0
#> 
#> Alternative Hypothesis:          True tau is not equal to 0
#> 
#> Test Name:                       Kendall's Test for Trend
#>                                  (with continuity correction)
#> 
#> Estimated Parameter(s):          tau       = -5.439909e-02
#>                                  slope     = -1.891285e+03
#>                                  intercept =  1.256181e+09
#> 
#> Estimation Method:               slope:      Theil/Sen Estimator
#>                                  intercept:  Conover's Estimator
#> 
#> Data:                            y = df[[sample_date_col]]
#>                                  x = df[[result_col]]     
#> 
#> Sample Size:                     5588
#> 
#> Number NA/NaN/Inf's:             290
#> 
#> Test Statistic:                  z = -6.109096
#> 
#> P-value:                         1.001968e-09
#> 
#> Confidence Interval for:         slope
#> 
#> Confidence Interval Method:      Gilbert's Modification
#>                                  of Theil/Sen Method
#> 
#> Confidence Interval Type:        two-sided
#> 
#> Confidence Level:                95%
#> 
#> Confidence Interval:             LCL = -8352.126
#>                                  UCL =     0.000
#> 

kendall_trend(
  gw,
  conf.level = 0.90
)
#> Warning: There were 290 nonfinite values in x : 290 NA's
#> Warning: 290 observations with NA/NaN/Inf in 'x' and 'y' removed.
#> 
#> Results of Hypothesis Test
#> --------------------------
#> 
#> Null Hypothesis:                 tau = 0
#> 
#> Alternative Hypothesis:          True tau is not equal to 0
#> 
#> Test Name:                       Kendall's Test for Trend
#>                                  (with continuity correction)
#> 
#> Estimated Parameter(s):          tau       = -5.439909e-02
#>                                  slope     = -1.891285e+03
#>                                  intercept =  1.256181e+09
#> 
#> Estimation Method:               slope:      Theil/Sen Estimator
#>                                  intercept:  Conover's Estimator
#> 
#> Data:                            y = df[[sample_date_col]]
#>                                  x = df[[result_col]]     
#> 
#> Sample Size:                     5588
#> 
#> Number NA/NaN/Inf's:             290
#> 
#> Test Statistic:                  z = -6.109096
#> 
#> P-value:                         1.001968e-09
#> 
#> Confidence Interval for:         slope
#> 
#> Confidence Interval Method:      Gilbert's Modification
#>                                  of Theil/Sen Method
#> 
#> Confidence Interval Type:        two-sided
#> 
#> Confidence Level:                90%
#> 
#> Confidence Interval:             LCL = -7146.97
#>                                  UCL =     0.00
#> 
```
