geochemUI <- function(id) {
  ns <- NS(id)

  bslib::navset_card_pill(
    bslib::nav_panel(
      "Piper",
      piperUI(ns("piper"))
    ),

    bslib::nav_panel(
      "Durov",
      durovUI(ns("durov"))
    ),

    bslib::nav_panel(
      "Schoeller",
      schoellerUI(ns("schoeller"))
    ),

    bslib::nav_panel(
      "Stiff",
      stiffUI(ns("stiff"))
    ),

    bslib::nav_panel(
      "Major Ions",
      majorIonsUI(ns("major_ions"))
    ),

    bslib::nav_panel(
      "Charge Balance",
      chargeBalanceUI(ns("charge_balance"))
    )
  )
}
