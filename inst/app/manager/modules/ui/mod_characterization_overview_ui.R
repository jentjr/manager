characterizationOverviewUI <- function(id) {
  ns <- NS(id)

  bslib::layout_column_wrap(
    width = 1 / 4,

    bslib::value_box(
      title = "Samples",
      value = textOutput(
        ns("n_samples")
      )
    ),

    bslib::value_box(
      title = "Locations",
      value = textOutput(
        ns("n_locations")
      )
    ),

    bslib::value_box(
      title = "Analytes",
      value = textOutput(
        ns("n_analytes")
      )
    ),

    bslib::value_box(
      title = "Date Range",
      value = textOutput(
        ns("date_range")
      )
    )
  )
}
