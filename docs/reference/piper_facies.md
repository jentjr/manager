# Piper Hydrochemical Facies

Classifies groundwater samples using normalized major-ion percentages
derived from Piper diagram coordinates.

## Usage

``` r
piper_facies(df, ...)

# S3 method for class 'data.frame'
piper_facies(df, location, analyte, result, unit, sample_date, ...)

# S3 method for class 'env_schema'
piper_facies(
  df,
  threshold = 50,
  x_cation = "calcium",
  y_cation = "magnesium",
  z_cation = c("sodium", "potassium"),
  x_anion = "chloride",
  y_anion = "bicarbonate",
  z_anion = "sulfate",
  ...
)
```

## Arguments

- df:

  A data frame or env_schema object.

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

- threshold:

  Minimum ionic percentage required for a component to be classified as
  dominant.

- x_cation, y_cation, z_cation:

  Cation components.

- x_anion, y_anion, z_anion:

  Anion components.

## Value

A data frame containing ionic percentages and hydrochemical facies
classifications.

## Details

Classification is based on normalized ionic percentages.

Cation and anion dominance are evaluated independently.

Samples without valid Piper coordinates receive missing facies
classifications.
