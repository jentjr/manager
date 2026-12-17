piperServer <- function(
  id,
  data
) {
  moduleServer(
    id,
    function(input, output, session) {
      # ---------------------------------------------
      # Schema metadata
      # ---------------------------------------------

      location_col <- reactive({
        req(data())

        location_var(data())
      })

      analyte_col <- reactive({
        req(data())

        analyte_id_var()
      })

      sample_date_col <- reactive({
        req(data())

        sample_date_var(data())
      })

      # ---------------------------------------------
      # Optional arguments
      # ---------------------------------------------

      optional_input <- function(value) {
        if (
          is.null(value) ||
            length(value) == 0L ||
            identical(value, "")
        ) {
          return(NULL)
        }

        value
      }

      scale_analyte <- reactive({
        optional_input(input$scale_analyte)
      })

      color_col <- reactive({
        optional_input(input$color_col)
      })

      shape_col <- reactive({
        optional_input(input$shape_col)
      })

      plot_title <- reactive({
        optional_input(input$title)
      })

      # ---------------------------------------------
      # Available locations and analytes
      # ---------------------------------------------

      locations <- reactive({
        req(data())

        sort(
          unique(
            as.character(
              stats::na.omit(
                data()[[location_col()]]
              )
            )
          )
        )
      })

      analytes <- reactive({
        req(data())

        sort(
          unique(
            as.character(
              stats::na.omit(
                data()[[analyte_col()]]
              )
            )
          )
        )
      })

      # ---------------------------------------------
      # Update location selection
      # ---------------------------------------------

      observeEvent(
        locations(),
        {
          available <- locations()

          current <- isolate(
            input$locations
          )

          selected <- intersect(
            current,
            available
          )

          if (length(selected) == 0L) {
            selected <- available
          }

          updateSelectizeInput(
            session,
            "locations",
            choices = available,
            selected = selected,
            server = TRUE
          )
        },
        ignoreInit = FALSE
      )

      # ---------------------------------------------
      # Update analyte selections
      # ---------------------------------------------

      ion_defaults <- list(
        x_cation = "calcium",
        y_cation = "magnesium",
        z_cation = c(
          "sodium",
          "potassium"
        ),
        x_anion = "chloride",
        y_anion = "bicarbonate",
        z_anion = "sulfate"
      )

      observeEvent(
        analytes(),
        {
          available <- analytes()

          for (id in names(ion_defaults)) {
            current <- isolate(
              input[[id]]
            )

            multiple <- id %in%
              c(
                "z_cation",
                "x_anion"
              )

            selected <- intersect(
              current,
              available
            )

            # Apply defaults when no valid selection exists.
            if (length(selected) == 0L) {
              selected <- intersect(
                ion_defaults[[id]],
                available
              )
            }

            if (!multiple && length(selected) > 1L) {
              selected <- selected[1]
            }

            updateSelectizeInput(
              session,
              id,
              choices = available,
              selected = selected,
              server = TRUE
            )
          }

          # Scaling analyte

          current_scale <- isolate(
            input$scale_analyte
          )

          selected_scale <- if (
            !is.null(current_scale) &&
              current_scale %in% available
          ) {
            current_scale
          } else {
            ""
          }

          updateSelectizeInput(
            session,
            "scale_analyte",
            choices = c(
              "None" = "",
              available
            ),
            selected = selected_scale,
            server = TRUE
          )
        },
        ignoreInit = FALSE
      )

      # ---------------------------------------------
      # Update aesthetic column selections
      # ---------------------------------------------

      observeEvent(
        data(),
        {
          df <- data()

          available <- names(df)

          # Exclude analyte-level fields from
          # sample-level aesthetic selections.

          excluded <- c(
            analyte_var(df),
            analyte_id_var(),
            analysis_result_var(df),
            ".analysis_result",
            ".analysis_unit",
            ".original_lab_result",
            ".original_lab_unit"
          )

          available <- setdiff(
            available,
            excluded
          )

          current_color <- isolate(
            input$color_col
          )

          current_shape <- isolate(
            input$shape_col
          )

          selected_color <- if (
            !is.null(current_color) &&
              current_color %in% available
          ) {
            current_color
          } else {
            ""
          }

          selected_shape <- if (
            !is.null(current_shape) &&
              current_shape %in% available
          ) {
            current_shape
          } else {
            ""
          }

          updateSelectInput(
            session,
            "color_col",
            choices = c(
              "Location (Default)" = "",
              available
            ),
            selected = selected_color
          )

          updateSelectInput(
            session,
            "shape_col",
            choices = c(
              "None" = "",
              available
            ),
            selected = selected_shape
          )
        },
        ignoreInit = FALSE
      )

      # ---------------------------------------------
      # Filter data by location
      # ---------------------------------------------

      filtered_data <- reactive({
        req(
          data(),
          input$locations
        )

        df <- data()

        validate_env_schema(df)

        loc_col <- location_col()

        df |>
          dplyr::filter(
            .data[[loc_col]] %in%
              input$locations
          )
      })

      # ---------------------------------------------
      # Validate major-ion selections
      # ---------------------------------------------

      validate_ions <- reactive({
        required <- c(
          "x_cation",
          "y_cation",
          "z_cation",
          "x_anion",
          "y_anion",
          "z_anion"
        )

        for (id in required) {
          req(
            input[[id]],
            cancelOutput = TRUE
          )
        }

        TRUE
      })

      # ---------------------------------------------
      # Shared plotting arguments
      # ---------------------------------------------

      plot_args <- reactive({
        req(
          filtered_data(),
          validate_ions()
        )

        list(
          df = filtered_data(),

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

          color_col = color_col(),
          shape_col = shape_col(),

          facies_labels = input$facies_labels,
          facies_threshold = input$facies_threshold,
          facies_label_size = input$facies_label_size,

          grid_interval = input$grid_interval,
          percentage_label_size = input$percentage_label_size,

          alpha = input$alpha,
          point_size = input$point_size,
          max_point_size = input$max_point_size,
          label_size = input$label_size,

          title = plot_title()
        )
      })

      # ---------------------------------------------
      # Static Piper diagram
      # ---------------------------------------------

      static_plot <- reactive({
        req(!isTRUE(input$animate))

        withProgress(
          message = "Generating Piper Diagram",
          value = 0,
          {
            p <- do.call(
              piper_plot,
              plot_args()
            )

            incProgress(1)

            p
          }
        )
      })

      output$plot <- renderPlot({
        static_plot()
      })

      # ---------------------------------------------
      # Animated Piper diagram
      # ---------------------------------------------

      animation_plot <- reactive({
        req(isTRUE(input$animate))

        do.call(
          piper_animate,
          plot_args()
        )
      })

      output$animation <- renderImage(
        {
          req(
            isTRUE(input$animate),
            input$fps
          )

          withProgress(
            message = "Rendering Piper Animation",
            value = 0,
            {
              incProgress(
                0.2,
                detail = "Preparing animation..."
              )

              anim <- gganimate::animate(
                animation_plot(),
                fps = input$fps,
                renderer = gganimate::gifski_renderer()
              )

              incProgress(
                0.5,
                detail = "Saving animation..."
              )

              outfile <- tempfile(
                fileext = ".gif"
              )

              gganimate::anim_save(
                filename = outfile,
                animation = anim
              )

              incProgress(
                0.3,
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
