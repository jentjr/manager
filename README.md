
<!-- README.md is generated from README.Rmd. Please edit that file -->

[![R-CMD-check](https://github.com/jentjr/manager/actions/workflows/R-CMD-check.yaml/badge.svg)](...)
[![codecov](https://codecov.io/gh/jentjr/manager/graph/badge.svg?token=T8FL8YKtnP)](https://codecov.io/gh/jentjr/manager)

## Overview

`manager` provides a standardized workflow for environmental data
analysis in R.

The package centers around the `env_schema` class, a standardized
environmental data model built on top of tidy data principles. Once data
have been converted to `env_schema`, they can be analyzed, summarized,
visualized, and reported using a consistent workflow.

Key features include:

- Standardized environmental data structure (`env_schema`)
- Native compatibility with dplyr and the tidyverse
- Time-series, boxplot, Piper, and spatial visualizations
- Summary statistics and reporting utilities
- Importers for MANAGES databases

## Why manager?

Environmental datasets are often distributed across spreadsheets,
laboratory reports, groundwater databases, and regulatory exports.
`manager` provides a common data model(`env_schema`) that allows the
same analysis and plotting tools to work across data sources without
rewriting workflows for each project.

## Installation

Install the development version from GitHub:

``` r
install.packages("remotes")

remotes::install_github("jentjr/manager")
```

## Quick Start

``` r
library(dplyr)
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union
library(manager)

data(gw)

gw %>%
  filter(location_id == "MW-1",
         .analyte == "Chloride") %>%
  stats_summary()
#> # A tibble: 1 × 28
#>   location_id param_name   .analysis_unit     n n_used n_detect percent_censored
#>   <chr>       <chr>        <chr>          <int>  <int>    <int>            <dbl>
#> 1 MW-1        Chloride, t… mg/L              20     20       20                0
#> # ℹ 21 more variables: mean <dbl>, median <dbl>, sd <dbl>, var <dbl>,
#> #   min <dbl>, max <dbl>, cv <dbl>, `25%` <dbl>, `75%` <dbl>, IQR <dbl>,
#> #   mad <dbl>, censoring_class <chr>, distribution_method <chr>,
#> #   trend_method <chr>, trend_guidance <chr>, censored_method <chr>,
#> #   distribution_config <list>, interval_config <list>, interval_method <chr>,
#> #   comparison_method <chr>, decision_basis <chr>
```

## Environmental Data Standard

Datasets in `manager` use the `env_schema` class:

``` r
gw
#> # A tibble: 5,878 × 49
#>    location_id param_name    sample_date analysis_result default_unit lt_measure
#>  * <chr>       <chr>         <date>                <dbl> <chr>        <chr>     
#>  1 MW-2        Magnesium, d… 2008-10-28            36.3  mg/L         <NA>      
#>  2 MW-2        Sodium, diss… 2008-10-28            18.9  mg/L         <NA>      
#>  3 MW-2        Potassium, d… 2008-10-28             0.5  mg/L         <NA>      
#>  4 MW-2        Chloride, to… 2008-10-28            24.9  mg/L         <NA>      
#>  5 MW-2        Sulfate, tot… 2008-10-28           170    mg/L         <NA>      
#>  6 MW-2        Fluoride, to… 2008-10-28             0.29 mg/L         <NA>      
#>  7 MW-2        Arsenic, dis… 2008-10-28             1.9  ug/L         <NA>      
#>  8 MW-2        Barium, diss… 2008-10-28           107    ug/L         <NA>      
#>  9 MW-2        Beryllium, d… 2008-10-28             0.5  ug/L         <         
#> 10 MW-2        Boron, disso… 2008-10-28             2.34 mg/L         <NA>      
#> # ℹ 5,868 more rows
#> # ℹ 43 more variables: .analysis_result <dbl>, .analysis_unit <chr>,
#> #   .censored <lgl>, .source_analyte <chr>, .normalized_input <chr>,
#> #   .analyte <chr>, .analyte_id <chr>, .normalized_analyte <chr>,
#> #   .fraction <chr>, .is_known_analyte <lgl>, .result_type <chr>,
#> #   .detected <lgl>, .estimated <lgl>, .rejected <lgl>, .usable <lgl>,
#> #   .original_lab_result <dbl>, .analysis_method <chr>, …
```

Core environmental variables include:

- location
- analyte
- result
- date

Additional metadata such as units, qualifiers, detection limits,
coordinates, sample identifiers, and analytical methods can also be
stored and preserved by the schema.

## Import Data

``` r
gw <- read_manages3("Site.mdb")

gw <- read_manages4(
  server = "MY_MANAGES_SERVER",
  database = "MY_MANAGES_DATABASE",
  site = "MY_SITE"
)
```

## Visualize Data

``` r
# load example data and plot time series of selected wells and constituents
data("gw")

wells <- c("MW-1", "MW-2", "MW-3", "MW-4", "MW-5", "MW-6")

params <- c("Arsenic, dissolved",
            "Chloride, total"
            )

gw %>%
  filter(location_id %in% wells, param_name %in% params) %>%
  series_plot()
```

![](man/figures/README-time-series-1.png)<!-- -->![](man/figures/README-time-series-2.png)<!-- -->

``` r
# create boxplots filled by gradient
gw %>%
  filter(param_name == "Chloride, total", 
         location_id %in% c("MW-1", "MW-2", "MW-3", "MW-4", "MW-5", "MW-6", "MW-7", "MW-8")) %>%
  mutate(gradient = if_else(location_id %in% wells, "upgradient", "downgradient")) %>% 
  boxplot(fill = "gradient")
```

![](man/figures/README-boxplots-1.png)<!-- -->

Piper Diagrams and more…

``` r
gw %>%
  piper_plot(
    title = "Example Piper Diagram"
    )
```

![](man/figures/README-piper-plot-1.png)<!-- -->

## Interactive Exploration

manager also includes a Shiny application:

``` r
manager::manager()
```
