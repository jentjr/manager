geochemServer <- function(
  id,
  data
) {
  moduleServer(
    id,
    function(
      input,
      output,
      session
    ) {
      piperServer(
        "piper",
        data
      )

      durovServer(
        "durov",
        data
      )

      schoellerServer(
        "schoeller",
        data
      )

      stiffServer(
        "stiff",
        data
      )
    }
  )
}
