#' Geochemistry Summary
#'
#' Creates a sample-level hydrochemical summary by combining
#' major-ion component concentrations and charge-balance
#' calculations.
#'
#' @return
#' A data frame containing one record per location and
#' sample-date combination.
#'
#' Returned variables include major-ion component concentrations (meq/L):
#'
#' \itemize{
#'   \item calcium;
#'   \item magnesium;
#'   \item sodium;
#'   \item potassium;
#'   \item sodium_potassium;
#'   \item chloride;
#'   \item sulfate;
#'   \item alkalinity;
#'   \item complete_chemistry;
#'   \item total_cations;
#'   \item total_anions;
#'   \item charge_balance_pct;
#'   \item charge_balance_abs;
#'   \item charge_balance_status.
#' }
#'
#' @export
geochemistry_summary <- function(df, ...) {
  UseMethod("geochemistry_summary")
}

#' @rdname geochemistry_summary
#'
#' @param df A data frame or env_schema object.
#'
#' @export
geochemistry_summary.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  geochemistry_summary(
    df,
    ...
  )
}


#' @rdname geochemistry_summary
#'
#' @param df A data frame or env_schema object.
#'
#' @details
#' Geochemistry summaries combine:
#'
#' \itemize{
#'   \item major-ion component concentrations;
#'   \item chemistry completeness evaluation;
#'   \item total cation and anion charge;
#'   \item ionic charge-balance calculations.
#' }
#'
#' One record is returned per
#' location/sample-date combination.
#'
#' @return
#' A data frame containing sample-level geochemical summaries.
#'
#' @export
geochemistry_summary.env_schema <- function(
  df,
  ...
) {
  validate_env_schema(df)

  chemistry_df <-
    .prepare_hydrochemical_schema(
      df
    )

  major <-
    .calculate_major_ions(
      chemistry_df
    )

  balance <-
    .calculate_charge_balance(
      chemistry_df
    )

  dplyr::left_join(
    major,
    balance,
    by = c(
      location_var(df),
      sample_date_var(df)
    )
  )
}

#' Prepare Hydrochemistry Data
#'
#' Extracts, standardizes, and converts major-ion chemistry data for
#' hydrogeochemical analysis.
#'
#' `prepare_hydrochemical_data()` is an S3 generic that supports both raw
#' data frames and `env_schema` objects.
#'
#' For data frames, environmental column mappings must be supplied.
#' For `env_schema` objects, mapped schema fields are used
#' automatically.
#'
#' Major-ion analytes are standardized, duplicate measurements are
#' consolidated, and analytical results are converted to
#' milliequivalents per liter (meq/L).
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' An `env_schema` object containing standardized major-ion
#' chemistry data.
#'
#' @examples
#' data(gw)
#'
#' chem <- prepare_hydrochemical_data(gw)
#'
#' chem
#'
#' @export
prepare_hydrochemical_data <- function(df, ...) {
  UseMethod("prepare_hydrochemical_data")
}

#' @rdname prepare_hydrochemical_data
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @details
#' For data frames, `prepare_hydrochemical_data()` first converts the
#' supplied data to an `env_schema` object using the specified
#' column mappings and then dispatches to
#' [prepare_hydrochemical_data.env_schema()].
#'
#' @export
prepare_hydrochemical_data.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  prepare_hydrochemical_data(
    df,
    ...
  )
}

#' @rdname prepare_hydrochemical_data
#'
#' @details
#' `prepare_hydrochemical_data()` serves as the primary preprocessing
#' function for geochemical analyses and diagrams.
#'
#' The function:
#'
#' \itemize{
#'   \item select hydrochemical analytes;
#'   \item aggregates duplicate measurements;
#'   \item converts concentrations to milliequivalents per liter
#'   (meq/L).
#' }
#'
#' Duplicate measurements within a location and sample-date
#' combination are averaged prior to conversion.
#'
#' @section Output Structure:
#'
#' One record is returned for each unique analyte, location, and
#' sample-date combination.
#'
#' Analytical concentrations are available in both native units and
#' standardized milliequivalent units suitable for geochemical
#' calculations.
#'
#' @examples
#' data(gw)
#'
#' prepare_hydrochemical_data(gw)
#'
#' @export
prepare_hydrochemical_data.env_schema <- function(
  df,
  ...
) {
  validate_env_schema(df)

  .prepare_hydrochemical_schema(
    df = df
  )
}

#' Determine major-ion chemistry completeness
#'
#' @noRd
.major_ion_completeness <- function(
  components
) {
  stats::complete.cases(
    components[,
      c(
        "calcium",
        "magnesium",
        "sodium_potassium",
        "chloride",
        "sulfate",
        "alkalinity"
      )
    ]
  )
}

#' Major Ion Components
#'
#' Calculates aggregated major-ion component concentrations for
#' hydrogeochemical evaluation.
#'
#' `major_ions()` is an S3 generic that supports both raw data
#' frames and `env_schema` objects.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A data frame containing one record per location and sample-date
#' combination.
#'
#' @export
major_ions <- function(df, ...) {
  UseMethod("major_ions")
}

#' @rdname major_ions
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @details
#' For data frames, `major_ions()` first converts the supplied data
#' to an `env_schema` object and then dispatches to
#' [major_ions.env_schema()].
#'
#' @export
major_ions.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  major_ions(
    df,
    ...
  )
}

#' @rdname major_ions
#'
#' @details
#' Major-ion concentrations are calculated from analytical results
#' converted to milliequivalents per liter (meq/L).
#'
#' @section Output Variables:
#'
#' Returned variables include:
#'
#' \itemize{
#'   \item `calcium`
#'   \item `magnesium`
#'   \item `sodium`
#'   \item `potassium`
#'   \item `sodium_potassium`
#'   \item `chloride`
#'   \item `sulfate`
#'   \item `alkalinity`
#'   \item `complete_chemistry`
#'   Logical indicator showing whether all major ions
#'   required for hydrochemical interpretation are
#'   available for the sample.
#'
#' }
#'
#' All concentrations are expressed in milliequivalents per liter
#' (meq/L).
#'
#' @examples
#' data(gw)
#'
#' major_ions(gw)
#'
#' @export
major_ions.env_schema <- function(
  df,
  ...
) {
  validate_env_schema(df)

  df |> .prepare_hydrochemical_schema() |> .calculate_major_ions()
}

#' Charge Balance Calculation
#'
#' Calculates the ionic charge balance of major-ion chemistry data.
#'
#' `charge_balance()` is an S3 generic that supports both raw data
#' frames and `env_schema` objects.
#'
#' For data frames, environmental column mappings must be supplied.
#' For `env_schema` objects, mapped schema fields are used
#' automatically.
#'
#' Charge balance is calculated using concentrations converted to
#' milliequivalents per liter (meq/L) and provides a quality-control
#' evaluation of analytical completeness and consistency.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A data frame containing:
#'
#' \itemize{
#'   \item location identifiers;
#'   \item sample dates;
#'   \item total cations (meq/L);
#'   \item total anions (meq/L);
#'   \item charge_balance_pct;
#'   \item charge_balance_abs;
#'   \item charge_balance_status.
#' }
#'
#' @examples
#' data(gw)
#'
#' charge_balance(gw)
#'
#' @export
charge_balance <- function(df, ...) {
  UseMethod("charge_balance")
}

#' @rdname charge_balance
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @details
#' For data frames, `charge_balance()` first converts the supplied
#' data to an `env_schema` object using the specified column mappings
#' and then dispatches to [charge_balance.env_schema()].
#'
#' @export
charge_balance.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  charge_balance(df, ...)
}

#' @rdname charge_balance
#'
#' @details
#' Charge balance is calculated from the sum of major dissolved
#' cations and anions after conversion to milliequivalents per liter
#' (meq/L).
#'
#' Major ions used in the calculation include:
#'
#' \itemize{
#'   \item calcium;
#'   \item magnesium;
#'   \item sodium;
#'   \item potassium;
#'   \item chloride;
#'   \item sulfate;
#'   \item bicarbonate (alkalinity).
#' }
#'
#' The charge balance percentage is calculated as:
#'
#' \deqn{
#' 100 \times
#' \frac{\sum cations - \sum anions}
#' {\sum cations + \sum anions}
#' }
#'
#' Values near zero generally indicate internally consistent
#' analytical results, whereas large positive or negative values may
#' indicate analytical error, missing constituents, transcription
#' errors, or unit-conversion problems.
#'
#' For `env_schema` objects, analyte, result, unit, sample_date, and
#' location fields are obtained directly from schema mappings.
#'
#' @section Output Structure:
#'
#' One record is returned for each unique location and sample-date
#' combination.
#'
#' When multiple measurements of the same analyte occur within a
#' location and sample-date group, values are averaged during
#' geochemical standardization prior to charge-balance calculation.
#'
#' Returned cation and anion totals are expressed in
#' milliequivalents per liter (meq/L).
#'
#' @section Interpretation:
#'
#' Typical charge balance error guidelines are:
#'
#' \describe{
#'   \item{< ±5\%}{
#'   Excellent agreement.
#'   }
#'
#'   \item{±5\% to ±10\%}{
#'   Generally acceptable for most environmental investigations.
#'   }
#'
#'   \item{> ±10\%}{
#'   May indicate incomplete chemistry or analytical issues and
#'   should be reviewed.
#'   }
#' }
#' Samples lacking sufficient major-ion chemistry are
#' assigned a charge_balance_status value of
#' `"Incomplete"`.
#'
#' These thresholds should be interpreted in the context of project
#' objectives, laboratory methods, and sample chemistry.
#'
#' @section Validation:
#'
#' Input data are validated for:
#'
#' \itemize{
#'   \item analyte resolution;
#'   \item major-ion chemistry availability;
#'   \item supported analytical units;
#'   \item successful conversion to milliequivalents;
#'   \item duplicate analyte measurements.
#' }
#'
#' @examples
#' data(gw)
#'
#' charge_balance(gw)
#'
#' @export
charge_balance.env_schema <- function(
  df,
  ...
) {
  validate_env_schema(df)

  df |>
    .prepare_hydrochemical_schema() |>
    .calculate_charge_balance()
}

#' Piper Diagram Coordinates
#'
#' Creates Piper-diagram coordinate data from major-ion chemistry.
#'
#' `piper_data()` is an S3 generic that supports both raw data
#' frames and `env_schema` objects.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A data frame containing Piper plotting coordinates.
#'
#' @export
piper_data <- function(df, ...) {
  UseMethod("piper_data")
}

#' @rdname piper_data
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @export
piper_data.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  piper_data(
    df,
    ...
  )
}

#' @rdname piper_data
#'
#' @inheritParams piper_plot.env_schema
#'
#' @details
#' Major-ion concentrations are converted to milliequivalents per
#' liter (meq/L), normalized to ionic percentages, and transformed
#' into Piper plotting coordinates.
#'
#' @section Output Variables:
#'
#' \itemize{
#'   \item `cation_x`
#'   \item `cation_y`
#'   \item `anion_x`
#'   \item `anion_y`
#'   \item `diamond_x`
#'   \item `diamond_y`
#' }
#'
#' One row is returned for each unique location and sample-date
#' combination.
#'
#' @examples
#' data(gw)
#'
#' piper_data(gw)
#'
#' @export
piper_data.env_schema <- function(
  df,
  x_cation = "calcium",
  y_cation = "magnesium",
  z_cation = c(
    "sodium",
    "potassium"
  ),
  x_anion = "chloride",
  y_anion = "bicarbonate",
  z_anion = "sulfate",
  scale_analyte = NULL,
  ...
) {
  validate_env_schema(df)

  .transform_piper_data(
    df = df,
    x_cation = x_cation,
    y_cation = y_cation,
    z_cation = z_cation,
    x_anion = x_anion,
    y_anion = y_anion,
    z_anion = z_anion,
    scale_analyte = scale_analyte
  )
}

#' Piper Hydrochemical Facies
#'
#' Classifies groundwater samples using normalized major-ion
#' percentages derived from Piper diagram coordinates.
#'
#' @param df A data frame or env_schema object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A data frame containing ionic percentages and hydrochemical
#' facies classifications.
#'
#' @export
piper_facies <- function(df, ...) {
  UseMethod("piper_facies")
}

#' @rdname piper_facies
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @export
piper_facies.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  piper_facies(
    df,
    ...
  )
}

#' @rdname piper_facies
#'
#' @param threshold Minimum ionic percentage required for
#'   a component to be classified as dominant.
#'
#' @param x_cation,y_cation,z_cation Cation components.
#' @param x_anion,y_anion,z_anion Anion components.
#'
#' @details
#' Classification is based on normalized ionic percentages.
#'
#' Cation and anion dominance are evaluated independently.
#'
#' Samples without valid Piper coordinates receive missing
#' facies classifications.
#'
#' @export
piper_facies.env_schema <- function(
  df,
  threshold = 50,
  x_cation = "calcium",
  y_cation = "magnesium",
  z_cation = c(
    "sodium",
    "potassium"
  ),
  x_anion = "chloride",
  y_anion = "bicarbonate",
  z_anion = "sulfate",
  ...
) {
  validate_env_schema(df)

  # Validate the threshold even when the input has no samples.
  .classify_hydrochemical_component(
    left = numeric(),
    top = numeric(),
    right = numeric(),
    labels = c("A", "B", "C"),
    threshold = threshold
  )

  coordinates <- piper_data(
    df,
    x_cation = x_cation,
    y_cation = y_cation,
    z_cation = z_cation,
    x_anion = x_anion,
    y_anion = y_anion,
    z_anion = z_anion
  )

  .transform_piper_facies(
    piper_df = coordinates,
    threshold = threshold
  )
}

#' Durov Diagram Coordinates
#'
#' Creates Durov-diagram coordinate data from major-ion chemistry.
#'
#' `durov_data()` is an S3 generic that supports both raw data
#' frames and `env_schema` objects.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A data frame containing Durov plotting coordinates.
#'
#' @export
durov_data <- function(df, ...) {
  UseMethod("durov_data")
}

#' @rdname durov_data
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @export
durov_data.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  durov_data(
    df,
    ...
  )
}

#' @rdname durov_data
#'
#' @details
#' Major-ion concentrations are converted to normalized ionic
#' percentages and transformed into Durov projection coordinates.
#'
#' @section Output Variables:
#'
#' Returned data include:
#'
#' \itemize{
#'   \item major-ion component totals;
#'   \item cation-triangle coordinates;
#'   \item anion-triangle coordinates;
#'   \item `durov_x`;
#'   \item `durov_y`;
#'   \item `durov_x_plot`;
#'   \item `durov_y_plot`.
#' }
#'
#' @examples
#' data(gw)
#'
#' durov_data(gw)
#'
#' @export
durov_data.env_schema <- function(
  df,
  ...
) {
  validate_env_schema(df)

  df |>
    .prepare_hydrochemical_schema() |>
    .transform_durov_data()
}

#' Schoeller Diagram Data
#'
#' Creates Schoeller-diagram plotting data from major-ion chemistry.
#'
#' `schoeller_data()` is an S3 generic that supports both raw data
#' frames and `env_schema` objects.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A tidy data frame containing Schoeller-diagram plotting data.
#'
#' @export
schoeller_data <- function(df, ...) {
  UseMethod("schoeller_data")
}

#' @rdname schoeller_data
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @details
#' For data frames, `schoeller_data()` first converts the supplied
#' data to an `env_schema` object and then dispatches to
#' [schoeller_data.env_schema()].
#'
#' @export
schoeller_data.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  schoeller_data(
    df,
    ...
  )
}

#' @rdname schoeller_data
#'
#' @details
#' Major-ion concentrations are converted to milliequivalents per
#' liter (meq/L) and transformed into the categorical structure
#' required for Schoeller diagrams.
#'
#' Sodium and potassium are combined into a single `"Na + K"`
#' category consistent with standard Schoeller-diagram
#' conventions.
#'
#' @section Output Variables:
#'
#' Returned variables include:
#'
#' \itemize{
#'   \item location identifier;
#'   \item sample date;
#'   \item `schoeller_axis`;
#'   \item `analysis_result`.
#' }
#'
#' Schoeller axis levels are returned in the following order:
#'
#' \itemize{
#'   \item `Ca`
#'   \item `Mg`
#'   \item `Na + K`
#'   \item `Cl`
#'   \item `SO4`
#'   \item `Alk`
#' }
#'
#' The returned `analysis_result` values are expressed in
#' milliequivalents per liter (meq/L).
#'
#' @section Output Structure:
#'
#' Multiple rows are returned for each sample. Each row represents
#' a single Schoeller-axis category for a given location and sample
#' date.
#'
#' @examples
#' data(gw)
#'
#' schoeller_data(gw)
#'
#' @export
schoeller_data.env_schema <- function(
  df,
  ...
) {
  validate_env_schema(df)

  df |>
    .prepare_hydrochemical_schema() |>
    .transform_schoeller_data()
}

#' Stiff Diagram Coordinates
#'
#' Creates Stiff-diagram polygon coordinates from major-ion
#' chemistry.
#'
#' `stiff_data()` is an S3 generic that supports both raw data
#' frames and `env_schema` objects.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A data frame containing Stiff-diagram polygon vertices.
#'
#' @export
stiff_data <- function(df, ...) {
  UseMethod("stiff_data")
}

#' @rdname stiff_data
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @export
stiff_data.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  stiff_data(
    df,
    ...
  )
}

#' @rdname stiff_data
#'
#' @inheritParams stiff_plot.env_schema
#'
#' @details
#' Major-ion chemistry is converted to milliequivalent
#' concentrations and transformed into Stiff-diagram polygon
#' coordinates.
#'
#' Unlike most geochemical summary functions, multiple rows are
#' returned for each sample because each location/date combination
#' is expanded into a sequence of polygon vertices.
#'
#' @section Output Variables:
#'
#' Returned variables include:
#'
#' \itemize{
#'   \item `vertex`
#'   \item `ion`
#'   \item `stiff_x`
#'   \item `stiff_y`
#'   \item `label_side`
#' }
#'
#' When `scale_analyte` is supplied, a `scale_value` column is also
#' returned.
#'
#' @examples
#' data(gw)
#'
#' stiff_data(gw)
#'
#' @export
stiff_data.env_schema <- function(
  df,
  scale_analyte = NULL,
  ...
) {
  validate_env_schema(df)

  .transform_stiff_data(
    df = df,
    scale_analyte = scale_analyte
  )
}

#' Major ion components
#'
#' @noRd
.major_ion_components <- function() {
  list(
    calcium = "calcium",

    magnesium = "magnesium",

    sodium = "sodium",

    potassium = "potassium",

    sodium_potassium = c(
      "sodium",
      "potassium"
    ),

    chloride = "chloride",

    sulfate = "sulfate",

    alkalinity = "bicarbonate"
  )
}

#' Hydrochem components
#'
#' @noRd
.hydrochem_components <- function() {
  list(
    calcium = "calcium",

    magnesium = "magnesium",

    sodium = "sodium",

    potassium = "potassium",

    sodium_potassium = c(
      "sodium",
      "potassium"
    ),

    fluoride = "fluoride",

    chloride = "chloride",

    sulfate = "sulfate",

    alkalinity = "bicarbonate"
  )
}

#' Create geochemical component summaries
#'
#' Aggregates chemistry data into derived geochemical component
#' groups.
#'
#' Components may represent individual ions or combinations of
#' multiple analytes. Values are summed within each location and
#' sample-date combination.
#'
#' @param chemistry_df Standardized geochemical data set.
#' @param components Named list of analyte identifiers used to
#' construct each component.
#' @param value_col Column containing values to aggregate.
#'
#' @return
#' A data frame containing one row per location and sample date with
#' one column generated for each requested component.
#'
#' @noRd
.create_geochemical_components <- function(
  chemistry_df,
  components,
  value_col = NULL
) {
  if (is.null(value_col)) {
    value_col <- analysis_result_meq_var()
  }

  location_col <- location_var(
    chemistry_df
  )

  sample_date_col <- sample_date_var(
    chemistry_df
  )

  analyte_id_col <- analyte_id_var()

  keys <- chemistry_df |>
    dplyr::distinct(
      .data[[location_col]],
      .data[[sample_date_col]]
    )

  component_dfs <- purrr::imap(
    components,
    function(analytes, component_name) {
      chemistry_df |>
        dplyr::filter(
          .data[[analyte_id_col]] %in% analytes
        ) |>
        dplyr::group_by(
          .data[[location_col]],
          .data[[sample_date_col]]
        ) |>
        dplyr::summarise(
          value = {
            x <- .data[[value_col]]

            if (all(is.na(x))) {
              NA_real_
            } else {
              sum(
                x,
                na.rm = TRUE
              )
            }
          },
          .groups = "drop"
        ) |>
        dplyr::rename(
          !!component_name := value
        )
    }
  )

  result <- keys

  for (component_df in component_dfs) {
    result <- result |>
      dplyr::left_join(
        component_df,
        by = c(
          location_col,
          sample_date_col
        )
      )
  }

  result
}

#' Major cations
#'
#' @noRd
.major_cations <- function() {
  c(
    "calcium",
    "magnesium",
    "sodium",
    "potassium"
  )
}

#' Major anions
#'
#' @noRd
.major_anions <- function() {
  c(
    "chloride",
    "sulfate",
    "bicarbonate"
  )
}

#' Calculate ionic charge balance
#'
#' Calculates total cation charge, total anion charge, and charge
#' balance error for standardized major-ion chemistry data.
#'
#' Charge balance is calculated using analyte concentrations
#' expressed in milliequivalents per liter (meq/L).
#'
#' @param chemistry_df Standardized major-ion chemistry data.
#'
#' @return
#' A data frame containing total cations, total anions, and charge
#' balance percentage for each sample.
#'
#' @noRd
.calculate_charge_balance <- function(
  chemistry_df
) {
  major <- .calculate_major_ions(
    chemistry_df
  )

  location_col <- location_var(chemistry_df)
  sample_date_col <- sample_date_var(chemistry_df)

  major |>
    dplyr::mutate(
      total_cations = calcium +
        magnesium +
        sodium_potassium,

      total_anions = chloride +
        sulfate +
        alkalinity,

      charge_balance_pct = dplyr::if_else(
        complete_chemistry &
          (total_cations + total_anions) > 0,
        100 * (total_cations - total_anions) / (total_cations + total_anions),
        NA_real_
      ),

      charge_balance_abs = abs(
        charge_balance_pct
      ),

      charge_balance_status = dplyr::case_when(
        !complete_chemistry ~ "Incomplete",
        !is.finite(charge_balance_abs) ~ "Incomplete",

        charge_balance_abs >= 10 |
          dplyr::near(
            charge_balance_abs,
            10,
            tol = 1e-8
          ) ~ "Review",

        charge_balance_abs >= 5 |
          dplyr::near(
            charge_balance_abs,
            5,
            tol = 1e-8
          ) ~ "Acceptable",

        TRUE ~ "Excellent"
      )
    ) |>
    dplyr::select(
      dplyr::all_of(
        c(location_col, sample_date_col)
      ),
      total_cations,
      total_anions,
      charge_balance_pct,
      charge_balance_abs,
      charge_balance_status
    )
}

#' Calculate major-ion groups
#'
#' Calculates commonly used major-ion component groups from
#' standardized chemistry data.
#'
#' Major-ion concentrations are aggregated by sample and expressed
#' in milliequivalents per liter (meq/L).
#'
#' @param chemistry_df Standardized major-ion chemistry data.
#'
#' @return
#' A data frame containing major-ion component totals for each
#' sample.
#'
#' @noRd
.calculate_major_ions <- function(
  chemistry_df
) {
  result <- .create_geochemical_components(
    chemistry_df,
    .major_ion_components(),
    value_col = analysis_result_meq_var()
  )

  result |>
    dplyr::mutate(
      complete_chemistry = .major_ion_completeness(
        dplyr::pick(
          calcium,
          magnesium,
          sodium_potassium,
          chloride,
          sulfate,
          alkalinity
        )
      )
    )
}

#' Calculate ternary plotting coordinates
#'
#' Converts three-component compositions into normalized ternary
#' percentages and Cartesian plotting coordinates.
#'
#' Component values are normalized to percentages of the total
#' composition before coordinate transformation.
#'
#' @param left Left-axis component values.
#' @param top Top-axis component values.
#' @param right Right-axis component values.
#' @param x_offset Horizontal offset applied to generated
#' coordinates.
#' @param prefix Optional column-name prefix.
#'
#' @return
#' A tibble containing normalized percentages and Cartesian ternary
#' coordinates.
#'
#' @noRd
.calculate_ternary_coordinates <- function(
  left,
  top,
  right,
  x_offset = 0,
  prefix = NULL
) {
  n <- length(left)

  if (length(top) != n || length(right) != n) {
    rlang::abort(
      "Ternary components must have equal lengths."
    )
  }

  components <- cbind(left = left, top = top, right = right)

  valid <- rowSums(
    is.finite(components) & components >= 0
  ) ==
    3L

  total <- rowSums(components)

  valid <- valid & is.finite(total) & total > 0

  percentages <- matrix(NA_real_, nrow = n, ncol = 3)

  if (any(valid)) {
    percentages[valid, ] <- 100 * components[valid, drop = FALSE] / total[valid]
  }

  out <- tibble::tibble(
    left_pct = percentages[, 1],

    top_pct = percentages[, 2],

    right_pct = percentages[, 3],

    x = x_offset +
      right_pct +
      top_pct / 2,

    y = sqrt(3) / 2 * top_pct
  )

  if (!is.null(prefix)) {
    names(out) <- paste0(
      prefix,
      "_",
      names(out)
    )
  }

  out
}

#' Calculate cation ternary coordinates
#'
#' Converts normalized cation compositions into Piper or Durov
#' cation-triangle coordinates.
#'
#' @param left Calcium component values.
#' @param top Magnesium component values.
#' @param right Sodium-plus-potassium component values.
#'
#' @return
#' A tibble containing cation percentages and plotting
#' coordinates.
#'
#' @noRd
.calculate_cation_triangle <- function(
  left,
  top,
  right
) {
  .calculate_ternary_coordinates(
    left = left,
    top = top,
    right = right,
    x_offset = 0,
    prefix = "cation"
  )
}

#' Calculate anion ternary coordinates
#'
#' Converts normalized anion compositions into Piper or Durov
#' anion-triangle coordinates.
#'
#' @param left Alkalinity component values.
#' @param top Sulfate component values.
#' @param right Chloride-plus-fluoride component values.
#' @param x_offset Horizontal plotting offset.
#'
#' @return
#' A tibble containing anion percentages and plotting
#' coordinates.
#'
#' @noRd
.calculate_anion_triangle <- function(
  left,
  top,
  right,
  x_offset = 120
) {
  .calculate_ternary_coordinates(
    left = left,
    top = top,
    right = right,
    x_offset = x_offset,
    prefix = "anion"
  )
}

#' Prepare geochemical chemistry data
#'
#' Filter, standardize, and summarize geochemical analytes.
#'
#' Results are grouped by location, sample date, and canonical
#' analyte identifier.
#'
#' Duplicate measurements within a sample are averaged.
#'
#' @param df An env_schema object.
#' @param analyte_ids Canonical analyte identifiers to retain.
#'
#' @return
#' A standardized env_schema object containing only the requested
#' analytes.
#'
#' @section Processing Steps:
#'
#' \itemize{
#'   \item requested analyte identifiers are filtered;
#'   \item duplicate measurements are consolidated;
#'   \item analytical results are summarized;
#'   \item analytical metadata are preserved;
#'   \item schema metadata are restored.
#' }
#'
#' @noRd
.prepare_geochemical_data <- function(
  df,
  analyte_ids = NULL
) {
  if (!inherits(df, "env_schema")) {
    rlang::abort(
      "df must inherit from 'env_schema'."
    )
  }

  validate_env_schema(df)

  location_col <- location_var(df)
  sample_date_col <- sample_date_var(df)
  analyte_col <- analyte_var(df)
  analyte_id_col <- analyte_id_var()

  out <- df

  if (!is.null(analyte_ids)) {
    analyte_ids <- unique(
      analyte_ids
    )

    out <- out |>
      dplyr::filter(
        .data[[analyte_id_col]] %in%
          analyte_ids
      )
  }

  out <- out |>
    dplyr::group_by(
      .data[[location_col]],
      .data[[sample_date_col]],
      .data[[analyte_id_col]]
    ) |>
    dplyr::summarise(
      !!analyte_col := dplyr::first(
        .data[[analyte_col]]
      ),

      .original_lab_result = .safe_mean(
        .original_lab_result
      ),

      .original_lab_unit = dplyr::first(
        .original_lab_unit
      ),

      .analysis_result = .safe_mean(
        .analysis_result
      ),

      .analysis_unit = dplyr::first(
        .analysis_unit
      ),

      .detected = any(
        .detected,
        na.rm = TRUE
      ),

      .censored = any(
        .censored,
        na.rm = TRUE
      ),

      .estimated = any(
        .estimated,
        na.rm = TRUE
      ),

      .rejected = all(
        .rejected
      ),

      .usable = any(
        .usable,
        na.rm = TRUE
      ),

      .groups = "drop"
    )

  .restore_geochemical_schema(
    out,
    df
  )
}

#' Prepare chemistry category data
#'
#' @param df An env_schema object.
#' @param analyte_ids Analyte identifiers to retain.
#'
#' @return env_schema
#'
#' @noRd
.prepare_chemistry_category <- function(
  df,
  analyte_ids
) {
  .prepare_geochemical_data(
    df,
    analyte_ids = analyte_ids
  )
}

#' Prepare major ion chemistry data
#'
#' Extracts major-ion analytes, standardizes analytical results,
#' and converts concentrations to milliequivalents per liter
#' (meq/L).
#'
#' This function serves as the primary preprocessing step for
#' charge-balance calculations and geochemical diagrams.
#'
#' @param df An env_schema object.
#' @param analyte_ids Major-ion analytes to retain.
#'
#' @return
#' An env_schema object containing standardized major-ion chemistry
#' data expressed in milliequivalents per liter (meq/L).
#'
#' @noRd
.prepare_hydrochemical_schema <- function(
  df
) {
  .prepare_chemistry_category(
    df,
    analyte_ids = .hydrochem_ids()
  ) |>
    convert_analytes_to_meq()
}

#' Prepare Trace Metal Chemistry Data
#'
#' @param df An env_schema object.
#' @param analyte_ids Analyte identifiers to retain.
#'
#' @return env_schema
#'
#' @noRd
.prepare_trace_metal_data <- function(
  df
) {
  .prepare_chemistry_category(
    df,
    analyte_ids = .trace_metal_ids()
  )
}

#' Prepare Radionuclide Chemistry Data
#'
#' @param df An env_schema object.
#' @param analyte_ids Analyte identifiers to retain.
#'
#' @return env_schema
#'
#' @noRd
.prepare_radionuclide_data <- function(
  df
) {
  .prepare_chemistry_category(
    df,
    analyte_ids = .radionuclide_ids()
  )
}

#' Prepare General Chemistry Data
#'
#' @param df An env_schema object.
#' @param analyte_ids Analyte identifiers to retain.
#'
#' @return env_schema
#'
#' @noRd
.prepare_general_chemistry_data <- function(
  df
) {
  .prepare_chemistry_category(
    df,
    analyte_ids = .general_chemistry_ids()
  )
}

#' @keywords internal
#' @noRd
.count_incomplete_major_chemistry <- function(
  chemistry_df
) {
  major <- .calculate_major_ions(chemistry_df)

  sum(!major$complete_chemistry)
}

#' Transform chemistry data for Piper diagrams
#'
#' Converts major-ion chemistry into cation-triangle,
#' anion-triangle, and central-diamond coordinates used by Piper
#' diagrams.
#'
#' Major-ion concentrations are converted to normalized ionic
#' percentages before coordinate transformation.
#'
#' @param df Environmental chemistry data.
#' @param x_cation,y_cation,z_cation Cation components.
#' @param x_anion,y_anion,z_anion Anion components.
#' @param scale_analyte Optional canonical analyte identifier used for point scaling.
#'
#' @return
#' A data frame containing Piper plotting coordinates and optional
#' scaling variables.
#'
#' @details
#' Geochemical component aggregation and Piper-coordinate
#' calculations are performed using canonical analyte identifiers
#' (`analyte_id`) to ensure consistent behavior across matching modes.
#'
#' @noRd
.transform_piper_data <- function(
  df,
  x_cation,
  y_cation,
  z_cation,
  x_anion,
  y_anion,
  z_anion,
  scale_analyte = NULL
) {
  validate_env_schema(df)

  if (
    !is.null(scale_analyte) &&
      length(scale_analyte) != 1
  ) {
    rlang::abort(
      paste(
        "`scale_analyte` must be a single canonical analyte identifier."
      )
    )
  }

  location_col <- location_var(df)
  sample_date_col <- sample_date_var(df)

  # ---------------------------------------------------
  # Build chemistry data
  # ---------------------------------------------------

  chemistry_df <- .prepare_hydrochemical_schema(
    df = df
  )

  n_missing <- .count_incomplete_major_chemistry(
    chemistry_df
  )

  if (n_missing > 0) {
    cli::cli_warn(
      paste0(
        n_missing,
        " sample(s) contained insufficient major-ion chemistry."
      )
    )
  }

  chemistry_df <- .create_geochemical_components(
    chemistry_df,
    list(
      piper_x_cation = x_cation,
      piper_y_cation = y_cation,
      piper_z_cation = z_cation,
      piper_x_anion = x_anion,
      piper_y_anion = y_anion,
      piper_z_anion = z_anion
    )
  )

  # ---------------------------------------------------
  # Optional scaling analyte
  # ---------------------------------------------------

  scale_df <- NULL

  if (!is.null(scale_analyte)) {
    scale_df <- .prepare_geochemical_data(
      df = df,
      analyte_ids = scale_analyte
    )
  }

  # ---------------------------------------------------
  # Cation triangle
  # ---------------------------------------------------

  cations <- .calculate_cation_triangle(
    left = chemistry_df$piper_x_cation,
    top = chemistry_df$piper_y_cation,
    right = chemistry_df$piper_z_cation
  )

  # ---------------------------------------------------
  # Anion triangle
  # ---------------------------------------------------

  anions <- .calculate_anion_triangle(
    left = chemistry_df$piper_y_anion,
    top = chemistry_df$piper_z_anion,
    right = chemistry_df$piper_x_anion
  )

  # ---------------------------------------------------
  # Diamond
  # ---------------------------------------------------

  slope <- sqrt(3)

  b1 <- cations$cation_y -
    slope * cations$cation_x

  b2 <- anions$anion_y +
    slope * anions$anion_x

  diamond_x <- (b2 - b1) /
    (2 * slope)

  diamond_y <- slope * diamond_x + b1

  diamond <- tibble::tibble(
    diamond_x = diamond_x,
    diamond_y = diamond_y
  )

  result <- dplyr::bind_cols(
    chemistry_df,
    cations,
    anions,
    diamond
  )

  if (!is.null(scale_df)) {
    scale_values <- scale_df |>
      dplyr::mutate(
        .analysis_result = analysis_result(
          scale_df
        )
      ) |>
      dplyr::select(
        dplyr::all_of(
          c(
            location_col,
            sample_date_col
          )
        ),
        .analyte_id,
        .analysis_result
      ) |>
      tidyr::pivot_wider(
        names_from = .analyte_id,
        values_from = .analysis_result
      )

    result <- result |>
      dplyr::left_join(
        scale_values,
        by = c(
          location_col,
          sample_date_col
        )
      )
  }

  result |>
    dplyr::select(
      dplyr::all_of(
        c(
          location_col,
          sample_date_col
        )
      ),
      cation_x,
      cation_y,
      anion_x,
      anion_y,
      diamond_x,
      diamond_y,
      dplyr::any_of(unique(scale_analyte))
    )
}

#' Transform Piper Coordinates to Hydrochemical Facies
#'
#' @param piper_df Piper coordinate data.
#' @param threshold Dominance threshold.
#'
#' @return Data frame containing ionic percentages and facies.
#'
#' @noRd
.transform_piper_facies <- function(
  piper_df,
  threshold = 50
) {
  .validate_required_cols(
    piper_df,
    c(
      "cation_x",
      "cation_y",
      "anion_x",
      "anion_y"
    )
  )

  cations <- .inverse_ternary_coordinates(
    x = piper_df$cation_x,
    y = piper_df$cation_y
  )

  anions <- .inverse_ternary_coordinates(
    x = piper_df$anion_x,
    y = piper_df$anion_y,
    x_offset = 120
  )

  cation_facies <- .classify_hydrochemical_component(
    left = cations$left_pct,
    top = cations$top_pct,
    right = cations$right_pct,
    labels = c(
      "Calcium",
      "Magnesium",
      "Sodium-Potassium"
    ),
    threshold = threshold
  )

  anion_facies <- .classify_hydrochemical_component(
    left = anions$left_pct,
    top = anions$top_pct,
    right = anions$right_pct,
    labels = c(
      "Bicarbonate",
      "Sulfate",
      "Chloride"
    ),
    threshold = threshold
  )

  cation_facies[
    cation_facies == "Mixed"
  ] <- "Mixed Cations"

  anion_facies[
    anion_facies == "Mixed"
  ] <- "Mixed Anions"

  water_type <- dplyr::if_else(
    !is.na(cation_facies) &
      !is.na(anion_facies),
    paste(
      cation_facies,
      anion_facies,
      sep = "-"
    ),
    NA_character_
  )

  dplyr::bind_cols(
    piper_df,

    tibble::tibble(
      calcium_pct = cations$left_pct,
      magnesium_pct = cations$top_pct,
      sodium_potassium_pct = cations$right_pct,

      bicarbonate_pct = anions$left_pct,
      sulfate_pct = anions$top_pct,
      chloride_pct = anions$right_pct,

      cation_facies = cation_facies,
      anion_facies = anion_facies,
      water_type = water_type
    )
  )
}

#' Transform Chemistry for Schoeller Diagrams
#'
#' Converts standardized major-ion chemistry into
#' sample-level Schoeller plotting data.
#'
#' Missing ions are retained as NA values.
#'
#' @param chemistry_df Standardized hydrochemical data.
#'
#' @return A tibble containing Schoeller coordinates.
#'
#' @noRd
.transform_schoeller_data <- function(
  chemistry_df
) {
  location_col <- location_var(chemistry_df)
  sample_date_col <- sample_date_var(chemistry_df)

  analyte_col <- analyte_id_var()
  result_col <- analysis_result_meq_var()

  keys <- c(
    location_col,
    sample_date_col
  )

  .validate_required_cols(
    chemistry_df,
    c(keys, analyte_col, result_col)
  )

  axis_levels <- c(
    "Ca",
    "Mg",
    "Na + K",
    "Cl",
    "SO4",
    "Alk"
  )

  # Preserve observed sample combinations.
  samples <- chemistry_df |>
    dplyr::ungroup() |>
    dplyr::distinct(
      dplyr::across(
        dplyr::all_of(keys)
      )
    )

  # Aggregate concentrations by sample and ion.
  results <- chemistry_df |>
    dplyr::ungroup() |>
    dplyr::mutate(
      schoeller_axis = dplyr::case_when(
        .data[[analyte_col]] == "calcium" ~ "Ca",
        .data[[analyte_col]] == "magnesium" ~ "Mg",
        .data[[analyte_col]] %in%
          c("sodium", "potassium") ~ "Na + K",
        .data[[analyte_col]] == "chloride" ~ "Cl",
        .data[[analyte_col]] == "sulfate" ~ "SO4",
        .data[[analyte_col]] == "bicarbonate" ~ "Alk",
        TRUE ~ NA_character_
      )
    ) |>
    dplyr::filter(
      !is.na(schoeller_axis)
    ) |>
    dplyr::group_by(
      dplyr::across(
        dplyr::all_of(keys)
      ),
      schoeller_axis
    ) |>
    dplyr::summarise(
      analysis_result = {
        x <- .data[[result_col]]

        if (all(is.na(x))) {
          NA_real_
        } else {
          sum(x, na.rm = TRUE)
        }
      },
      .groups = "drop"
    )

  # Generate exactly six ion categories per sample.
  skeleton <- tidyr::crossing(
    samples,
    schoeller_axis = axis_levels
  )

  skeleton |>
    dplyr::left_join(
      results,
      by = c(
        stats::setNames(keys, keys),
        "schoeller_axis"
      ),
      relationship = "one-to-one"
    ) |>
    dplyr::mutate(
      schoeller_axis = factor(
        schoeller_axis,
        levels = axis_levels,
        ordered = TRUE
      )
    ) |>
    dplyr::arrange(
      dplyr::across(
        dplyr::all_of(keys)
      ),
      schoeller_axis
    )
}

#' Transform chemistry for Stiff diagrams
#'
#' Converts major-ion chemistry into Stiff-diagram polygon
#' coordinates.
#'
#' Cations are represented on the left side of the diagram and
#' anions on the right side using milliequivalent concentrations.
#'
#' @param df Environmental chemistry data.
#' @param scale_analyte Optional canonical analyte identifier used for polygon
#' coloring.
#'
#' @return
#' A data frame containing Stiff-diagram vertices and optional
#' scaling values.
#'
#' @noRd
.transform_stiff_data <- function(
  df,
  scale_analyte = NULL
) {
  validate_env_schema(df)

  if (
    !is.null(scale_analyte) &&
      length(scale_analyte) != 1
  ) {
    rlang::abort(
      paste(
        "`scale_analyte` must be a single canonical analyte identifier."
      )
    )
  }

  location_col <- location_var(df)
  sample_date_col <- sample_date_var(df)

  # ---------------------------------------------------
  # Build chemistry data
  # ---------------------------------------------------

  chemistry_df <- .prepare_hydrochemical_schema(
    df = df
  )

  components <- .create_geochemical_components(
    chemistry_df,
    .major_ion_components()
  )

  complete <- .major_ion_completeness(
    components
  )

  n_incomplete <- sum(!complete)

  if (n_incomplete > 0L) {
    cli::cli_warn(
      paste0(
        n_incomplete,
        " sample(s) contained insufficient major-ion chemistry."
      )
    )
  }

  components <- components[
    complete,
    ,
    drop = FALSE
  ]

  if (nrow(components) == 0) {
    out <- tibble::tibble(
      !!location_col := df[[location_col]][0],
      !!sample_date_col := df[[sample_date_col]][0],
      vertex = integer(),
      ion = character(),
      stiff_x = numeric(),
      stiff_y = numeric(),
      label_side = character()
    )

    if (!is.null(scale_analyte)) {
      out$scale_value <- numeric()
    }

    return(out)
  }

  results <- components |>
    purrr::pmap_dfr(
      function(...) {
        vals <- list(...)

        loc_value <- vals[[location_col]]
        date_value <- vals[[sample_date_col]]

        calcium <- vals$calcium
        magnesium <- vals$magnesium
        sodium_potassium <- vals$sodium_potassium
        chloride <- vals$chloride
        sulfate <- vals$sulfate
        alkalinity <- vals$alkalinity

        tibble::tibble(
          !!location_col := loc_value,
          !!sample_date_col := date_value,

          vertex = 1:7,

          ion = c(
            "Na + K",
            "Ca",
            "Mg",
            "SO[4]",
            "HCO[3]",
            "Cl",
            "Na + K"
          ),

          stiff_x = c(
            -sodium_potassium,
            -calcium,
            -magnesium,
            sulfate,
            alkalinity,
            chloride,
            -sodium_potassium
          ),

          stiff_y = c(
            3,
            2,
            1,
            1,
            2,
            3,
            3
          )
        ) |>
          dplyr::mutate(
            label_side = dplyr::if_else(
              ion %in%
                c(
                  "Na + K",
                  "Ca",
                  "Mg"
                ),
              "left",
              "right"
            )
          )
      }
    ) |>
    dplyr::ungroup()

  scale_df <- NULL

  if (!is.null(scale_analyte)) {
    scale_df <- .prepare_geochemical_data(
      df = df,
      analyte_ids = scale_analyte
    )

    scale_values <- scale_df |>
      dplyr::select(
        dplyr::all_of(
          c(
            location_col,
            sample_date_col
          )
        ),
        scale_value = .analysis_result
      )

    results <- results |>
      dplyr::left_join(
        scale_values,
        by = c(
          location_col,
          sample_date_col
        )
      )
  }

  results |>
    dplyr::arrange(
      .data[[location_col]],
      .data[[sample_date_col]],
      vertex
    )
}

#' Transform Chemistry for Durov Diagrams
#'
#' Converts major-ion chemistry into normalized
#' Durov coordinates.
#'
#' @param chemistry_df Standardized major-ion chemistry.
#'
#' @return A data frame containing Durov coordinates.
#'
#' @noRd
.transform_durov_data <- function(
  chemistry_df
) {
  components <- .create_geochemical_components(
    chemistry_df,
    .major_ion_components()
  )

  complete <- .major_ion_completeness(
    components
  )

  n_incomplete <- sum(!complete)

  if (n_incomplete > 0L) {
    cli::cli_warn(
      paste0(
        n_incomplete,
        " sample(s) contained insufficient major-ion chemistry."
      )
    )
  }

  # Preserve incomplete samples in the output.
  # Their coordinates remain NA.

  cations <- .calculate_durov_cation(
    calcium = components$calcium,
    magnesium = components$magnesium,
    sodium_potassium = components$sodium_potassium
  )

  anions <- .calculate_durov_anion(
    bicarbonate = components$alkalinity,
    sulfate = components$sulfate,
    chloride = components$chloride
  )

  geometry <- .durov_geometry_spec()

  durov_x <- anions$anion_x - 100

  durov_y <- cations$cation_y

  durov_x_plot <- geometry$square_xmin +
    geometry$square_size * durov_x / 100

  durov_y_plot <- geometry$square_ymin +
    geometry$square_size * durov_y / 100

  result <- dplyr::bind_cols(
    components,
    cations,
    anions,
    tibble::tibble(
      durov_x = durov_x,
      durov_y = durov_y,
      durov_x_plot = durov_x_plot,
      durov_y_plot = durov_y_plot
    )
  )

  result
}

#' Calculate Durov Cation Coordinates
#'
#' @param calcium Calcium concentration in meq/L.
#' @param magnesium Magnesium concentration in meq/L.
#' @param sodium_potassium Sodium plus potassium in meq/L.
#'
#' @return Tibble containing normalized percentages and coordinates.
#'
#' @noRd
.calculate_durov_cation <- function(
  calcium,
  magnesium,
  sodium_potassium
) {
  ternary <- .calculate_ternary_coordinates(
    left = calcium,
    top = magnesium,
    right = sodium_potassium
  )

  geometry <- .durov_geometry_spec()

  h <- geometry$triangle_height
  x0 <- geometry$square_xmin
  y0 <- geometry$square_ymin
  s <- geometry$square_size

  tibble::tibble(
    cation_calcium_pct = ternary$left_pct,
    cation_magnesium_pct = ternary$top_pct,
    cation_sodium_potassium_pct = ternary$right_pct,

    cation_x = x0 -
      h * ternary$right_pct / 100,

    cation_y = y0 +
      s * ternary$top_pct / 100 +
      s / 2 * ternary$right_pct / 100
  )
}

#' Calculate Durov Anion Coordinates
#'
#' @param bicarbonate Bicarbonate concentration in meq/L.
#' @param sulfate Sulfate concentration in meq/L.
#' @param chloride Chloride concentration in meq/L.
#'
#' @return Tibble containing normalized percentages and coordinates.
#'
#' @noRd
.calculate_durov_anion <- function(
  bicarbonate,
  sulfate,
  chloride
) {
  ternary <- .calculate_ternary_coordinates(
    left = bicarbonate,
    top = sulfate,
    right = chloride
  )

  geometry <- .durov_geometry_spec()

  h <- geometry$triangle_height
  x0 <- geometry$square_xmin
  y1 <- geometry$square_ymax
  s <- geometry$square_size

  tibble::tibble(
    anion_bicarbonate_pct = ternary$left_pct,
    anion_sulfate_pct = ternary$top_pct,
    anion_chloride_pct = ternary$right_pct,

    anion_x = x0 +
      s * ternary$top_pct / 100 +
      s / 2 * ternary$right_pct / 100,

    anion_y = y1 +
      h * ternary$right_pct / 100
  )
}

#' Durov Geometry Specification
#'
#' Defines the common geometric parameters used by
#' Durov coordinate calculations and plotting.
#'
#' @noRd
.durov_geometry_spec <- function() {
  list(
    square_xmin = 100,
    square_xmax = 200,
    square_ymin = 0,
    square_ymax = 100,
    square_size = 100,
    triangle_height = 50 * sqrt(3)
  )
}

#' Classify Dominant Hydrochemical Component
#'
#' Identifies a dominant component from three normalized
#' ionic percentages.
#'
#' A component is dominant when its percentage meets the
#' specified threshold and exceeds the other components.
#'
#' Tied or incomplete compositions are not assigned an
#' individual dominant component.
#'
#' @param left,top,right Numeric percentage vectors.
#' @param labels Character vector of three component labels.
#' @param threshold Minimum percentage for dominance.
#'
#' @return Character vector.
#'
#' @noRd
.classify_hydrochemical_component <- function(
  left,
  top,
  right,
  labels,
  threshold = 50
) {
  if (
    !is.numeric(threshold) ||
      length(threshold) != 1L ||
      !is.finite(threshold) ||
      threshold <= 100 / 3 ||
      threshold > 100
  ) {
    rlang::abort(
      "`threshold` must be greater than 100/3 and no greater than 100."
    )
  }

  if (
    !is.character(labels) ||
      length(labels) != 3L ||
      anyNA(labels)
  ) {
    rlang::abort(
      "`labels` must contain three non-missing names."
    )
  }

  n <- length(left)

  if (
    length(top) != n ||
      length(right) != n
  ) {
    rlang::abort(
      "Hydrochemical percentage vectors must have equal lengths."
    )
  }

  components <- cbind(
    left,
    top,
    right
  )

  valid <- rowSums(
    is.finite(components) &
      components >= 0 &
      components <= 100
  ) ==
    3L

  valid <- valid &
    is.finite(rowSums(components)) &
    abs(rowSums(components) - 100) < 1e-6

  result <- rep(
    NA_character_,
    n
  )

  if (!any(valid)) {
    return(result)
  }

  valid_components <- components[
    valid,
    ,
    drop = FALSE
  ]

  maximum <- apply(
    valid_components,
    1,
    max
  )

  winners <- valid_components >= maximum - 1e-8

  unique_winner <- rowSums(
    winners
  ) ==
    1L

  dominant <- maximum >= threshold - 1e-8 &
    unique_winner

  classification <- rep(
    "Mixed",
    nrow(valid_components)
  )

  if (any(dominant)) {
    index <- max.col(
      valid_components[
        dominant,
        ,
        drop = FALSE
      ],
      ties.method = "first"
    )

    classification[dominant] <- labels[index]
  }

  result[valid] <- classification

  result
}

#' Recover Ternary Percentages
#'
#' Converts Cartesian ternary coordinates back into
#' normalized ionic percentages.
#'
#' @param x,y Ternary plotting coordinates.
#' @param x_offset Horizontal triangle offset.
#'
#' @return Tibble containing left, top, and right percentages.
#'
#' @noRd
.inverse_ternary_coordinates <- function(
  x,
  y,
  x_offset = 0
) {
  top <- 2 * y / sqrt(3)

  right <- x -
    x_offset -
    top / 2

  left <- 100 -
    top -
    right

  tibble::tibble(
    left_pct = left,
    top_pct = top,
    right_pct = right
  )
}
