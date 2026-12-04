selectDataUI <- function(
  id
) {
  ns <- NS(id)

  tagList(
    selectizeInput(
      ns("sites"),
      "Sites",
      choices = NULL,
      multiple = TRUE
    ),

    selectizeInput(
      ns("locations"),
      "Locations",
      choices = NULL,
      multiple = TRUE
    ),

    selectizeInput(
      ns("constituents"),
      "Constituents",
      choices = NULL,
      multiple = TRUE
    )
  )
}
