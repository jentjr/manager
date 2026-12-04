selectDataServer <- function(
  id,
  multiple = TRUE
) {
  moduleServer(
    id,
    function(input, output, session) {
      #-----------------------------------------------------------------------
      # Initialize Site Selector
      #-----------------------------------------------------------------------

      observe({
        updateSelectizeInput(
          session,
          "sites",
          choices = site_list,
          selected = head(site_list, 1),
          server = TRUE
        )
      })

      #-----------------------------------------------------------------------
      # Available Locations
      #-----------------------------------------------------------------------

      locations <- reactive({
        req(input$sites)

        query |>
          filter(
            name %in% input$sites
          ) |>
          distinct(
            location_id
          ) |>
          collect() |>
          pull(
            location_id
          ) |>
          sort()
      })

      observeEvent(
        locations(),
        {
          updateSelectizeInput(
            session,
            "locations",
            choices = locations(),
            selected = head(
              locations(),
              1
            ),
            server = TRUE
          )
        },
        ignoreInit = TRUE
      )

      #-----------------------------------------------------------------------
      # Available Constituents
      #-----------------------------------------------------------------------

      constituents <- reactive({
        req(
          input$sites,
          input$locations
        )

        query |>
          filter(
            name %in% input$sites,
            location_id %in% input$locations
          ) |>
          distinct(
            param_name
          ) |>
          collect() |>
          pull(
            param_name
          ) |>
          sort()
      })

      observeEvent(
        constituents(),
        {
          updateSelectizeInput(
            session,
            "constituents",
            choices = constituents(),
            selected = head(
              constituents(),
              1
            ),
            server = TRUE
          )
        },
        ignoreInit = TRUE
      )

      #-----------------------------------------------------------------------
      # Analysis Dataset
      #-----------------------------------------------------------------------

      reactive({
        req(
          input$sites,
          input$locations,
          input$constituents
        )

        query |>
          filter(
            name %in% input$sites,
            location_id %in% input$locations,
            param_name %in% input$constituents
          ) |>
          collect() |>
          mutate(
            reporting_flag = .resolve_reporting_flag(
              flags,
              lt_measure
            )
          ) |>
          env_schema(
            location = location_id,
            sample_date = sample_date,
            analyte = param_name,
            result = analysis_result,
            unit = default_unit,
            sample_id = lab_id,
            reporting_flag = reporting_flag,
            reporting_limit = rl,
            detection_limit = detection_limit,
            achieved_mdc = achieved_mdc
          ) |>
          mutate(
            .site_id = site_id,
            .site_name = name,

            .latitude = north_coordinate,
            .longitude = east_coordinate,

            .coordinate_system = coordinate_reference,

            .water_class = water_class,
            .location_class = location_class,
            .well_type = well_type,

            .source_flag = flags,
            .source_lt_measure = lt_measure
          ) |>
          set_source_metadata(
            c(
              ".site_id",
              ".site_name",
              ".latitude",
              ".longitude",
              ".coordinate_system",
              ".water_class",
              ".location_class",
              ".well_type",
              ".source_flag",
              ".source_lt_measure"
            )
          )
      })
    }
  )
}
