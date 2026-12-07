server <- function(input, output, session) {
  #---------------------------------------------------------------------------
  # Data Page
  #---------------------------------------------------------------------------

  analysis_data <- dataPageServer(
    "data_page"
  )
  #---------------------------------------------------------------------------
  # Visualization Pages
  #---------------------------------------------------------------------------

  plotServer(
    "plots",
    analysis_data
  )

  geochemServer(
    "geochem",
    analysis_data
  )

  piperServer(
    "piper",
    analysis_data
  )

  #---------------------------------------------------------------------------
  # Analysis Pages
  #---------------------------------------------------------------------------

  statsServer(
    "stats",
    analysis_data
  )

  trendsServer(
    "trends",
    analysis_data
  )

  intervalServer(
    "intervals",
    analysis_data
  )

  outlierServer(
    "outliers",
    analysis_data
  )
}
