qaQcUI <- function(id) {
  ns <- NS(id)

  bslib::navset_card_pill(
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
