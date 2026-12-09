distributionServer <- function(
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
      observeEvent(
        data(),
        {
          current_locations <- isolate(
            input$locations
          )

          current_analytes <- isolate(
            input$analytes
          )

          location_choices <- sort(
            unique(data()$location_id)
          )

          analyte_choices <- sort(
            unique(data()$param_name)
          )

          updateSelectizeInput(
            session,
            "locations",
            choices = location_choices,
            selected = intersect(
              current_locations,
              location_choices
            ),
            server = TRUE
          )

          updateSelectizeInput(
            session,
            "analytes",
            choices = analyte_choices,
            selected = intersect(
              current_analytes,
              analyte_choices
            ),
            server = TRUE
          )
        }
      )

      filtered_data <- reactive({
        req(data())

        x <- data()

        if (length(input$locations) > 0) {
          x <- dplyr::filter(
            x,
            location_id %in% input$locations
          )
        }

        if (length(input$analytes) > 0) {
          x <- dplyr::filter(
            x,
            param_name %in% input$analytes
          )
        }

        x
      })

      available_group_vars <- reactive({
        intersect(
          c(
            "location_id",
            "param_name",
            "default_unit",
            "well_class"
          ),
          names(filtered_data())
        )
      })

      observeEvent(
        available_group_vars(),
        {
          labels <- c(
            location_id = "Location",
            param_name = "Analyte",
            default_unit = "Unit",
            well_class = "Well Class"
          )

          updateCheckboxGroupInput(
            session,
            "group_vars",
            choices = stats::setNames(
              available_group_vars(),
              labels[
                available_group_vars()
              ]
            ),
            selected = intersect(
              input$group_vars,
              available_group_vars()
            )
          )
        },
        ignoreInit = FALSE
      )

      group_vars <- reactive({
        selected <- intersect(
          input$group_vars,
          available_group_vars()
        )

        validate(
          need(
            length(selected) > 0,
            "Select at least one grouping variable."
          )
        )

        selected
      })

      distribution_config <- reactive({
        if (!isTRUE(input$manual_config)) {
          return("auto")
        }

        req(
          input$fit_method,
          input$alpha
        )

        validate(
          need(
            length(
              input$candidate_distributions
            ) >
              0,
            "Select at least one candidate distribution."
          )
        )

        censored_choices <- setdiff(
          input$candidate_distributions,
          "norm"
        )

        if (length(censored_choices) == 0) {
          censored_choices <- c(
            "lnorm",
            "gamma",
            "weibull"
          )
        }

        list(
          parametric = list(
            method = input$fit_method,
            alpha = input$alpha,
            choices = input$candidate_distributions
          ),

          censored = list(
            method = "pr_plot",
            alpha = input$alpha,
            choices = censored_choices,
            censoring.side = "left"
          )
        )
      })

      distribution_data <- reactive({
        req(data())

        filtered_data() |>
          dplyr::group_by(
            dplyr::across(
              dplyr::all_of(
                group_vars()
              )
            )
          ) |>
          estimate_distribution(
            distribution_config = distribution_config()
          )
      }) |>
        bindCache(
          filtered_data(),
          group_vars(),
          distribution_config()
        )

      distribution_display <- reactive({
        display_cols <- c(
          group_vars(),
          "n_used",
          "n_detect",
          "percent_censored",
          "censoring_class",
          "decision_basis",
          "distribution_method",
          "distribution",
          "trend_method",
          "interval_method",
          "comparison_method"
        )

        distribution_data() |>
          dplyr::select(
            dplyr::any_of(
              display_cols
            )
          )
      })

      recommendation_summary <- reactive({
        distribution_data() |>
          dplyr::count(
            distribution_method,
            sort = TRUE,
            name = "n_groups"
          )
      })

      distribution_summary <- reactive({
        x <- distribution_data()

        primary_method <- if (nrow(x) == 0) {
          NA_character_
        } else {
          x |>
            dplyr::count(
              distribution_method,
              sort = TRUE
            ) |>
            dplyr::slice_head(
              n = 1
            ) |>
            dplyr::pull(
              distribution_method
            ) |>
            dplyr::recode(
              parametric = "Parametric",
              ros_censored = "ROS-Censored",
              nonparametric = "Nonparametric",
              descriptive_only = "Descriptive Only",
              insufficient_data = "Insufficient Data"
            )
        }

        list(
          n_groups = nrow(x),

          primary_method = primary_method,

          n_censored = sum(
            x$percent_censored > 0,
            na.rm = TRUE
          ),

          n_problematic = sum(
            x$censoring_class %in%
              c(
                "high_censoring",
                "extreme_censoring",
                "all_nondetect"
              ),
            na.rm = TRUE
          ),

          n_high_censor = sum(
            x$censoring_class == "high_censoring",
            na.rm = TRUE
          ),

          n_extreme_censor = sum(
            x$censoring_class == "extreme_censoring",
            na.rm = TRUE
          )
        )
      })

      output$active_config <- renderText({
        cfg <- distribution_config()

        if (
          identical(
            cfg,
            "auto"
          )
        ) {
          return(
            paste(
              "Configuration: Automatic",
              "",
              "Distribution selection:",
              "Guidance-driven",
              "",
              "Source:",
              "statistical_decision()",
              "derive_decision()",
              sep = "\n"
            )
          )
        }

        labels <- c(
          sf = "Shapiro-Francia",
          sw = "Shapiro-Wilk",
          ppcc = "Probability Plot Correlation",
          proucl = "ProUCL",
          pr_plot = "Probability Plot"
        )

        paste(
          "Configuration: Manual Override",

          "",

          "Parametric",

          paste0(
            "  Method: ",
            labels[
              cfg$parametric$method
            ]
          ),

          paste0(
            "  Alpha: ",
            cfg$parametric$alpha
          ),

          paste0(
            "  Choices: ",
            paste(
              cfg$parametric$choices,
              collapse = ", "
            )
          ),

          "",

          "Censored",

          paste0(
            "  Method: ",
            labels[
              cfg$censored$method
            ]
          ),

          paste0(
            "  Alpha: ",
            cfg$censored$alpha
          ),

          paste0(
            "  Choices: ",
            paste(
              cfg$censored$choices,
              collapse = ", "
            )
          ),

          sep = "\n"
        )
      })

      output$active_grouping <- renderText({
        paste(
          group_vars(),
          collapse = ", "
        )
      })

      output$n_groups <- renderText({
        scales::comma(
          distribution_summary()$n_groups
        )
      })

      output$primary_method <- renderText({
        distribution_summary()$primary_method
      })

      output$n_censored <- renderText({
        scales::comma(
          distribution_summary()$n_censored
        )
      })

      output$n_problematic <- renderText({
        scales::comma(
          distribution_summary()$n_problematic
        )
      })

      output$n_high_censor <- renderText({
        scales::comma(
          distribution_summary()$n_high_censor
        )
      })

      output$n_extreme_censor <- renderText({
        scales::comma(
          distribution_summary()$n_extreme_censor
        )
      })

      output$n_locations <- renderText({
        scales::comma(
          dplyr::n_distinct(
            filtered_data()$location_id
          )
        )
      })

      output$n_analytes <- renderText({
        scales::comma(
          dplyr::n_distinct(
            filtered_data()$param_name
          )
        )
      })

      output$n_observations <- renderText({
        scales::comma(
          nrow(filtered_data())
        )
      })

      output$recommendation_table <-
        DT::renderDT({
          DT::datatable(
            recommendation_summary(),
            rownames = FALSE,
            options = list(
              dom = "t",
              paging = FALSE
            )
          )
        })

      output$table <- DT::renderDT({
        DT::datatable(
          distribution_display(),

          filter = "top",

          extensions = "Buttons",

          options = list(
            pageLength = 25,
            scrollX = TRUE,
            dom = "Bfrtip",
            buttons = c(
              "copy",
              "csv",
              "excel"
            )
          )
        )
      })
    }
  )
}
