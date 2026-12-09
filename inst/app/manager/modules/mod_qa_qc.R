qaQcServer <- function(id, data) {
  moduleServer(
    id,

    function(input, output, session) {
      chargeBalanceServer(
        "charge_balance",
        data
      )

      majorIonsServer(
        "major_ions",
        data
      )
    }
  )
}
