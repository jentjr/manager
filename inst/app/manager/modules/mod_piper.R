piperServer <- function(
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
      location_col <- reactive({
        req(data())

        location_var(
          data()
        )
      })

      analyte_col <- reactive({
        req(data())

        analyte_var(
          data()
        )
      })

      group_col <- reactive({
        if (
          is.null(input$group_col) ||
            identical(input$group_col, "")
        ) {
          NULL
        } else {
          input$group_col
        }
      })

      plot_title <- reactive({
        if (
          is.null(input$title) ||
            input$title == ""
        ) {
          NULL
        } else {
          input$title
        }
      })

      scale_analyte <- reactive({
        if (
          is.null(input$scale_analyte) ||
            identical(input$scale_analyte, "")
        ) {
          NULL
        } else {
          input$scale_analyte
        }
      })
      animation_plot <- reactive({
        piper_animate(
          piper_data(),

          analyte_matching = input$matching,

          x_cation = input$x_cation,
          y_cation = input$y_cation,

          z_cation = input$z_cation,

          x_anion = input$x_anion,
          y_anion = input$y_anion,
          z_anion = input$z_anion,

          scale_analyte = scale_analyte(),

          group_col = group_col(),

          transparency = input$transparency,

          pnt_size = input$point_size,

          label_size = input$label_size,

          x_cation_label = input$x_cation_label,
          y_cation_label = input$y_cation_label,
          z_cation_label = input$z_cation_label,

          x_anion_label = input$x_anion_label,
          y_anion_label = input$y_anion_label,
          z_anion_label = input$z_anion_label,

          x_z_anion_label = input$x_z_anion_label,
          x_y_cation_label = input$x_y_cation_label,

          title = plot_title()
        )
      })

      observe({
        req(data())

        loc_col <- location_col()

        locations <- sort(
          unique(
            stats::na.omit(
              data()[[loc_col]]
            )
          )
        )

        ana_col <- analyte_col()

        analytes <- sort(
          unique(
            stats::na.omit(
              data()[[ana_col]]
            )
          )
        )

        current_locations <- isolate(
          input$locations
        )

        selected_locations <- intersect(
          current_locations,
          locations
        )

        if (length(selected_locations) == 0) {
          selected_locations <- locations
        }

        updateSelectizeInput(
          session,
          "locations",
          choices = locations,
          selected = selected_locations,
          server = TRUE
        )

        current_scale <- isolate(
          input$scale_analyte
        )

        selected_scale <- if (
          !is.null(current_scale) &&
            current_scale %in% analytes
        ) {
          current_scale
        } else {
          ""
        }

        if (length(selected_scale) == 0) {
          selected_scale <- ""
        }

        updateSelectizeInput(
          session,
          "scale_analyte",
          choices = c(
            "None" = "",
            analytes
          ),
          selected = selected_scale,
          server = TRUE
        )

        updateSelectInput(
          session,
          "group_col",
          choices = c(
            "None" = "",
            names(data())
          )
        )
        updateSelectizeInput(
          session,
          "x_cation",
          choices = analytes,
          selected = "Calcium, dissolved",
          server = TRUE
        )

        updateSelectizeInput(
          session,
          "y_cation",
          choices = analytes,
          selected = "Magnesium, dissolved",
          server = TRUE
        )

        updateSelectizeInput(
          session,
          "z_cation",
          choices = analytes,
          selected = c(
            "Sodium, dissolved",
            "Potassium, dissolved"
          ),
          server = TRUE
        )

        updateSelectizeInput(
          session,
          "x_anion",
          choices = analytes,
          selected = c(
            "Chloride, total",
            "Fluoride, total"
          ),
          server = TRUE
        )

        updateSelectizeInput(
          session,
          "y_anion",
          choices = analytes,
          selected = "Alkalinity, total (lab)",
          server = TRUE
        )

        updateSelectizeInput(
          session,
          "z_anion",
          choices = analytes,
          selected = "Sulfate, total",
          server = TRUE
        )
      })

      piper_data <- reactive({
        req(
          data(),
          input$locations
        )

        loc_col <- location_col()

        data() |>
          dplyr::filter(
            .data[[loc_col]] %in%
              input$locations
          )
      })

      output$plot <- renderPlot({
        req(!isTRUE(input$animate))

        withProgress(
          message = "Generating Piper Diagram",
          value = 0,
          {
            incProgress(
              0.2,
              detail = "Preparing data..."
            )

            incProgress(
              0.5,
              detail = "Calculating Piper coordinates..."
            )

            p <- piper_plot(
              piper_data(),

              analyte_matching = input$matching,

              x_cation = input$x_cation,
              y_cation = input$y_cation,

              z_cation = input$z_cation,

              x_anion = input$x_anion,
              y_anion = input$y_anion,
              z_anion = input$z_anion,

              x_cation_label = input$x_cation_label,
              y_cation_label = input$y_cation_label,
              z_cation_label = input$z_cation_label,

              x_anion_label = input$x_anion_label,
              y_anion_label = input$y_anion_label,
              z_anion_label = input$z_anion_label,

              x_z_anion_label = input$x_z_anion_label,
              x_y_cation_label = input$x_y_cation_label,

              scale_analyte = scale_analyte(),

              group_col = group_col(),

              transparency = input$transparency,

              pnt_size = input$point_size,

              label_size = input$label_size,

              title = plot_title()
            )

            incProgress(
              1,
              detail = "Done"
            )

            p
          }
        )
      })

      output$animation <- renderImage(
        {
          req(isTRUE(input$animate))

          withProgress(
            message = "Rendering Animation",
            value = 0,
            {
              incProgress(
                0.2,
                detail = "Building frames..."
              )

              anim <- gganimate::animate(
                animation_plot(),
                fps = input$fps,
                renderer = gganimate::gifski_renderer()
              )

              incProgress(
                0.8,
                detail = "Saving GIF..."
              )

              outfile <- tempfile(
                fileext = ".gif"
              )

              gganimate::anim_save(
                outfile,
                animation = anim
              )

              incProgress(
                1,
                detail = "Complete"
              )

              list(
                src = outfile,
                contentType = "image/gif"
              )
            }
          )
        },
        deleteFile = TRUE
      )
    }
  )
}
