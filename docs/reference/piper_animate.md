# Animate Piper Diagrams

Creates an animated Piper diagram showing changes in hydrochemical
composition through sampling events.

## Usage

``` r
piper_animate(
  df,
  x_cation = "calcium",
  y_cation = "magnesium",
  z_cation = c("sodium", "potassium"),
  x_anion = "chloride",
  y_anion = "bicarbonate",
  z_anion = "sulfate",
  facies_labels = c("none", "unique", "all"),
  facies_threshold = 50,
  facies_label_size = 2.5,
  scale_analyte = NULL,
  color_col = NULL,
  shape_col = NULL,
  grid_interval = 20,
  alpha = 0.7,
  point_size = 3,
  max_point_size = 8,
  label_size = 3,
  percentage_label_size = 2.5,
  x_cation_label = "Ca^{\"2+\"}",
  y_cation_label = "Mg^{\"2+\"}",
  z_cation_label = "Na^{\"+\"} + K^{\"+\"}",
  x_anion_label = "Cl^{\"-\"}",
  y_anion_label = "HCO[3]^{\"-\"}",
  z_anion_label = "SO[4]^{\"2-\"}",
  x_z_anion_label = "SO[4]^{\"2-\"} + Cl^{\"-\"}",
  x_y_cation_label = "Ca^{\"2+\"} + Mg^{\"2+\"}",
  title = NULL
)
```

## Arguments

- df:

  An env_schema object.

- grid_interval:

  Percentage grid spacing.

- ...:

  Arguments passed on to
  [`piper_plot`](https://jentjr.github.io/manager/reference/piper_plot.md)

  `location`

  : Location identifier column.

  `analyte`

  : Analyte column.

  `result`

  : Analytical result column.

  `unit`

  : Reporting unit column.

  `sample_date`

  : Sample date column.

  `x_cation`

  : Character vector identifying analytes representing calcium.

  `y_cation`

  : Character vector identifying analytes representing magnesium.

  `z_cation`

  : Character vector identifying analytes representing sodium and
    potassium.

  `x_anion`

  : Character vector identifying analytes representing chloride.

  `y_anion`

  : Character vector identifying analytes representing bicarbonate.

  `z_anion`

  : Character vector identifying analytes representing sulfate.

  `x_cation_label`

  : Label for the calcium axis.

  `y_cation_label`

  : Label for the magnesium axis.

  `z_cation_label`

  : Label for the sodium plus potassium axis.

  `x_anion_label`

  : Label for the chloride axis.

  `y_anion_label`

  : Label for the bicarbonate/carbonate axis.

  `z_anion_label`

  : Label for the sulfate axis.

  `x_z_anion_label`

  : Label displayed on the upper-left side of the Piper diamond.

  `x_y_cation_label`

  : Label displayed on the upper-right side of the Piper diamond.

  `facies_labels`

  : Controls hydrochemical facies annotations in the Piper diamond.

    One of:

    none

    : No facies labels.

    unique

    : One label per distinct water type.

    all

    : One label per classified sample.

  `facies_threshold`

  : Minimum percentage required to classify a dominant ionic component.

  `facies_label_size`

  : Text size for facies labels.

  `scale_analyte`

  : Optional canonical analyte identifier used to scale point size
    according to standardized analytical concentrations.

  `color_col`

  : Optional column used to map point color. Defaults to the mapped
    location column. Supports categorical and numeric variables.

  `shape_col`

  : Optional column used to map point shape. Values are treated as
    categorical.

  `alpha`

  : Point transparency between 0 and 1.

  `point_size`

  : Minimum point size when analyte scaling is enabled, or constant
    point size otherwise.

  `max_point_size`

  : Maximum point size when scale_analyte is supplied.

  `label_size`

  : Axis label size.

  `title`

  : Optional plot title.

## Value

A gganimate plot object.

## Details

Static and animated diagrams share the same plotting framework, chemical
labels, and point aesthetics.
