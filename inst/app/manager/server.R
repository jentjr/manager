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

  explorationServer(
    "exploration",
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
  # QA/QC Pages
  #---------------------------------------------------------------------------
  qaQcServer(
    "qa_qc",
    analysis_data
  )
  #---------------------------------------------------------------------------
  # Analysis Pages
  #---------------------------------------------------------------------------

  characterizationServer(
    "characterization",
    analysis_data
  )

  comparisonServer(
    "comparison",
    analysis_data
  )

  trendServer(
    "trends",
    analysis_data
  )

  intervalServer(
    "intervals",
    analysis_data
  )
}
