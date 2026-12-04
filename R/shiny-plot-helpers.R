#' @noRd
.render_plot_list_ui <- function(
  plots,
  ns,
  prefix,
  height = 700
) {
  if (inherits(plots, "plot_error")) {
    return(
      tags$div(
        class = "alert alert-danger",
        plots$message
      )
    )
  }

  if (inherits(plots, "ggplot")) {
    return(
      plotOutput(
        ns(
          paste0(
            prefix,
            "_single"
          )
        ),
        height = height
      )
    )
  }

  tagList(
    lapply(
      seq_along(plots),
      function(i) {
        plotOutput(
          ns(
            paste0(
              prefix,
              "_",
              i
            )
          ),
          height = height
        )
      }
    )
  )
}

#' @noRd
.render_plot_list_server <- function(
  output,
  plots,
  prefix
) {
  if (inherits(plots, "plot_error")) {
    return(invisible(NULL))
  }

  if (inherits(plots, "ggplot")) {
    output[[paste0(
      prefix,
      "_single"
    )]] <- renderPlot({
      plots
    })

    return(invisible(NULL))
  }

  lapply(
    seq_along(plots),
    function(i) {
      local({
        idx <- i

        output[[paste0(
          prefix,
          "_",
          idx
        )]] <- renderPlot({
          plots[[idx]]
        })
      })
    }
  )
}
