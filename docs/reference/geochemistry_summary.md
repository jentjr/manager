# Geochemistry Summary

Creates a sample-level hydrochemical summary by combining major-ion
component concentrations and charge-balance calculations.

## Usage

``` r
geochemistry_summary(df, ...)

# S3 method for class 'data.frame'
geochemistry_summary(df, location, analyte, result, unit, sample_date, ...)

# S3 method for class 'env_schema'
geochemistry_summary(df, ...)
```

## Arguments

- df:

  A data frame or env_schema object.

## Value

A data frame containing one record per location and sample-date
combination.

Returned variables include major-ion component concentrations (meq/L):

- calcium;

- magnesium;

- sodium;

- potassium;

- sodium_potassium;

- chloride;

- sulfate;

- alkalinity;

- complete_chemistry;

- total_cations;

- total_anions;

- charge_balance_pct;

- charge_balance_abs;

- charge_balance_status.

A data frame containing sample-level geochemical summaries.

## Details

Geochemistry summaries combine:

- major-ion component concentrations;

- chemistry completeness evaluation;

- total cation and anion charge;

- ionic charge-balance calculations.

One record is returned per location/sample-date combination.
