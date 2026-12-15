# Schoeller Diagram

Creates a Schoeller diagram for comparing major-ion chemistry among
groundwater or surface water samples.

## Usage

``` r
schoeller_plot(df, ...)

# S3 method for class 'data.frame'
schoeller_plot(df, location, analyte, result, unit, sample_date, ...)

# S3 method for class 'env_schema'
schoeller_plot(df, facet_var = NULL, title = NULL, linewidth = 1, ...)
```

## Arguments

- df:

  Environmental chemistry data.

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

- facet_var:

  Column used for faceting. Must be either the mapped location field or
  mapped sample_date field. Defaults to the mapped location field.

- title:

  Optional plot title.

- linewidth:

  Line width.

## Value

A ggplot object.

## Details

\`schoeller_plot()\` is an S3 generic that supports both raw data frames
and \`env_schema\` objects.

For data frames, environmental column mappings must be supplied. For
\`env_schema\` objects, mapped schema fields are used automatically.

For data frames, \`schoeller_plot()\` first converts the supplied data
to an \`env_schema\` object using the specified column mappings and then
dispatches to \[schoeller_plot.env_schema()\].

Schoeller diagrams display major-ion concentrations on a logarithmic
scale and are commonly used to compare water chemistry among locations
and sampling events.

Major-ion concentrations are converted to milliequivalents per liter
(meq/L) and plotted as connected profiles across standard hydrochemical
ion categories.

Sodium and potassium are combined into a single \`"Na + K"\` axis
following conventional Schoeller diagram practice.

Missing analytes are permitted and omitted from the resulting profile.

For \`env_schema\` objects, analyte, result, unit, sample_date, and
location fields are determined from schema mappings.

## Faceting

If \`facet_var\` is the mapped location field, each location is
displayed in a separate panel and sample events are drawn as individual
profiles.

If \`facet_var\` is the mapped sample_date field, each sampling event is
displayed in a separate panel and locations are drawn as individual
profiles.

## Validation

Input data are validated for:

- analyte resolution;

- supported analytical units;

- major-ion chemistry availability;

- successful conversion to milliequivalents.

## Examples

``` r
data(gw)

schoeller_plot(gw)



schoeller_plot(
  gw,
  facet_var = sample_date_var(gw)
)
#> `geom_line()`: Each group consists of only one observation.
#> ℹ Do you need to adjust the group aesthetic?


schoeller_plot(
  gw,
  title = "Major Ion Chemistry",
  linewidth = 1.5
)

```
