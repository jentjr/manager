# Select a Statistical Method

Selects a statistical method using the active analysis plan and
statistical decision guidance.

## Usage

``` r
select_statistical_method(data, plan, allow_override = TRUE)
```

## Arguments

- data:

  Analysis data.

- plan:

  Statistical analysis plan.

- allow_override:

  Whether explicit method overrides are permitted.

## Value

A list containing method-selection metadata, decision metrics, and
configuration.

## Details

The recommended method is preserved when an explicit analyst override is
supplied.
