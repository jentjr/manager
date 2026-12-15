# Piper Diagram

Creates a Piper diagram for hydrochemical facies interpretation using
major-ion chemistry data.

## Usage

``` r
piper_plot(df, ...)

# S3 method for class 'data.frame'
piper_plot(df, location, analyte, result, unit, sample_date, ...)

# S3 method for class 'env_schema'
piper_plot(
  df,
  x_cation = "calcium",
  x_cation_label = "Ca^{\"2+\"}",
  y_cation = "magnesium",
  y_cation_label = "Mg^{\"2+\"}",
  z_cation = c("sodium", "potassium"),
  z_cation_label = "Na^{\"+\"} + K^{\"+\"}",
  x_anion = "chloride",
  x_anion_label = "Cl^{\"-\"}",
  y_anion = "bicarbonate",
  y_anion_label = "HCO[3]^{\"-\"}",
  z_anion = "sulfate",
  z_anion_label = "SO[4]^{\"2-\"}",
  x_z_anion_label = "SO[4]^{\"2-\"} + Cl^{\"-\"}",
  x_y_cation_label = "Ca^{\"2+\"} + Mg^{\"2+\"}",
  facies_labels = c("none", "unique", "all"),
  facies_threshold = 50,
  facies_label_size = 2.5,
  grid_interval = 20,
  percentage_label_size = 2.5,
  scale_analyte = NULL,
  color_col = NULL,
  shape_col = NULL,
  alpha = 0.7,
  point_size = 3,
  max_point_size = 8,
  label_size = 3,
  title = NULL,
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

- x_cation_label:

  Label for the calcium axis.

- y_cation:

  Character vector identifying analytes representing magnesium.

- y_cation_label:

  Label for the magnesium axis.

- z_cation:

  Character vector identifying analytes representing sodium and
  potassium.

- z_cation_label:

  Label for the sodium plus potassium axis.

- x_anion:

  Character vector identifying analytes representing chloride.

- x_anion_label:

  Label for the chloride axis.

- y_anion:

  Character vector identifying analytes representing bicarbonate.

- y_anion_label:

  Label for the bicarbonate/carbonate axis.

- z_anion:

  Character vector identifying analytes representing sulfate.

- z_anion_label:

  Label for the sulfate axis.

- x_z_anion_label:

  Label displayed on the upper-left side of the Piper diamond.

- x_y_cation_label:

  Label displayed on the upper-right side of the Piper diamond.

- facies_labels:

  Controls hydrochemical facies annotations in the Piper diamond.

  One of:

  none

  : No facies labels.

  unique

  : One label per distinct water type.

  all

  : One label per classified sample.

- facies_threshold:

  Minimum percentage required to classify a dominant ionic component.

- facies_label_size:

  Text size for facies labels.

- grid_interval:

  Numeric percentage interval used to generate Piper gridlines. Default
  is 20.

- scale_analyte:

  Optional canonical analyte identifier used to scale point size
  according to standardized analytical concentrations.

- color_col:

  Optional column used to map point color. Defaults to the mapped
  location column. Supports categorical and numeric variables.

- shape_col:

  Optional column used to map point shape. Values are treated as
  categorical.

- alpha:

  Point transparency between 0 and 1.

- point_size:

  Minimum point size when analyte scaling is enabled, or constant point
  size otherwise.

- max_point_size:

  Maximum point size when scale_analyte is supplied.

- label_size:

  Axis label size.

- title:

  Optional plot title.

## Value

A ggplot object containing a Piper diagram.

## Details

\`piper_plot()\` is an S3 generic that supports both raw data frames and
\`env_schema\` objects.

For data frames, environmental column mappings must be supplied. For
\`env_schema\` objects, mapped schema fields are used automatically.

For data frames, \`piper_plot()\` first converts the supplied data to an
\`env_schema\` object using the specified column mappings and then
dispatches to \[piper_plot.env_schema()\].

Piper diagrams display normalized major-ion chemistry within cation and
anion ternary plots and a central hydrochemical facies diamond.

Major ions are converted to milliequivalents per liter (meq/L),
normalized to ionic percentages, and transformed into Piper coordinates
before plotting.

For \`env_schema\` objects, analyte, result, unit, sample_date, and
location fields are obtained directly from schema mappings. Color and
shape mappings are resolved at the location/sample-date level.

When scale_analyte is supplied, concentrations are obtained using the
canonical analyte identifier and standardized analytical results.

Point-size scaling is applied consistently to the cation triangle, anion
triangle, and central diamond.

Missing scaling-analyte concentrations use point_size.

## Validation

Input data are validated for:

- required major ions;

- supported analytical units;

- duplicate analyte measurements;

- completeness of major-ion chemistry.

## Examples

``` r
data(gw)

piper_plot(gw)
#> Warning: 2 sample(s) contained insufficient major-ion chemistry.


piper_plot(
  gw,
  scale_analyte = "tds"
)
#> Warning: 2 sample(s) contained insufficient major-ion chemistry.


piper_plot(
  gw,
  x_cation_label = "Ca^{\"2+\"}"
)
#> Warning: 2 sample(s) contained insufficient major-ion chemistry.

```
