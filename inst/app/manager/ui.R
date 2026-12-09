ui <- bslib::page_navbar(
  title = "MANAGER",

  bslib::nav_panel(
    "Data Selection",

    dataPageUI(
      "data_page"
    )
  ),

  bslib::nav_panel(
    "QA/QC",

    qaQcUI(
      "qa_qc"
    )
  ),

  bslib::nav_panel(
    "Data Exploration",

    explorationUI(
      "exploration"
    )
  ),

  bslib::nav_panel(
    "Statistical Characterization",

    characterizeUI(
      "characterization"
    )
  ),

  bslib::nav_panel(
    "Trend Analysis",

    trendsUI(
      "trends"
    )
  ),

  bslib::nav_panel(
    "Comparative Analysis",

    comparisonUI(
      "comparison"
    )
  ),

  bslib::nav_panel(
    "Intervals",

    intervalsUI(
      "intervals"
    )
  ),

  bslib::nav_panel(
    "Geochemistry",

    geochemUI(
      "geochem"
    )
  )
)
