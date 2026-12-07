ui <- bslib::page_navbar(
  title = "MANAGER",

  bslib::nav_panel(
    "Data",

    dataPageUI(
      "data_page"
    )
  ),

  bslib::nav_panel(
    "Plots",

    plotsUI(
      "plots"
    )
  ),

  bslib::nav_panel(
    "Geochemistry",

    geochemUI(
      "geochem"
    )
  ),

  bslib::nav_panel(
    "Statistics",

    statsUI(
      "stats"
    )
  ),

  bslib::nav_panel(
    "Outliers",

    outliersUI(
      "outliers"
    )
  ),

  bslib::nav_panel(
    "Trends",

    trendsUI(
      "trends"
    )
  ),

  bslib::nav_panel(
    "Intervals",

    intervalsUI(
      "intervals"
    )
  )
)
