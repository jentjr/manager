# tests/testthat/test-durov_plot.R

# ==============================================================================
# Durov diagram tests
#
# Projection convention:
#
#   durov_x_plot = anion_x
#   durov_y_plot = cation_y
#
# Normalized square coordinates:
#
#   durov_x = 100 * (anion_x - square_xmin) / square_size
#   durov_y = 100 * (cation_y - square_ymin) / square_size
#
# The square is the intersection of:
#   - vertical projections from the anion triangle
#   - horizontal projections from the cation triangle
#
# ==============================================================================

# ------------------------------------------------------------------------------
# Fixtures
# ------------------------------------------------------------------------------

test_durov_raw <- tibble::tribble(
  ~location_id              , ~sample_date          , ~param_name ,
  ~analysis_result          , ~default_unit         ,

  # Calcium-bicarbonate
  "CA_HCO3"                 , as.Date("2020-01-01") ,
  "Calcium, dissolved"      ,                   100 , "mg/L"      ,

  "CA_HCO3"                 , as.Date("2020-01-01") ,
  "Magnesium, dissolved"    ,                     0 , "mg/L"      ,

  "CA_HCO3"                 , as.Date("2020-01-01") ,
  "Sodium, dissolved"       ,                     0 , "mg/L"      ,

  "CA_HCO3"                 , as.Date("2020-01-01") ,
  "Potassium, dissolved"    ,                     0 , "mg/L"      ,

  "CA_HCO3"                 , as.Date("2020-01-01") ,
  "Alkalinity, total (lab)" ,                   100 , "mg/L"      ,

  "CA_HCO3"                 , as.Date("2020-01-01") ,
  "Sulfate, total"          ,                     0 , "mg/L"      ,

  "CA_HCO3"                 , as.Date("2020-01-01") ,
  "Chloride, total"         ,                     0 , "mg/L"      ,

  # Sodium-chloride
  "NA_CL"                   , as.Date("2020-01-01") ,
  "Calcium, dissolved"      ,                     0 , "mg/L"      ,

  "NA_CL"                   , as.Date("2020-01-01") ,
  "Magnesium, dissolved"    ,                     0 , "mg/L"      ,

  "NA_CL"                   , as.Date("2020-01-01") ,
  "Sodium, dissolved"       ,                   100 , "mg/L"      ,

  "NA_CL"                   , as.Date("2020-01-01") ,
  "Potassium, dissolved"    ,                     0 , "mg/L"      ,

  "NA_CL"                   , as.Date("2020-01-01") ,
  "Alkalinity, total (lab)" ,                     0 , "mg/L"      ,

  "NA_CL"                   , as.Date("2020-01-01") ,
  "Sulfate, total"          ,                     0 , "mg/L"      ,

  "NA_CL"                   , as.Date("2020-01-01") ,
  "Chloride, total"         ,                   100 , "mg/L"      ,

  # Calcium-chloride
  "CA_CL"                   , as.Date("2020-01-01") ,
  "Calcium, dissolved"      ,                   100 , "mg/L"      ,

  "CA_CL"                   , as.Date("2020-01-01") ,
  "Magnesium, dissolved"    ,                     0 , "mg/L"      ,

  "CA_CL"                   , as.Date("2020-01-01") ,
  "Sodium, dissolved"       ,                     0 , "mg/L"      ,

  "CA_CL"                   , as.Date("2020-01-01") ,
  "Potassium, dissolved"    ,                     0 , "mg/L"      ,

  "CA_CL"                   , as.Date("2020-01-01") ,
  "Alkalinity, total (lab)" ,                     0 , "mg/L"      ,

  "CA_CL"                   , as.Date("2020-01-01") ,
  "Sulfate, total"          ,                     0 , "mg/L"      ,

  "CA_CL"                   , as.Date("2020-01-01") ,
  "Chloride, total"         ,                   100 , "mg/L"      ,

  # Sodium-bicarbonate
  "NA_HCO3"                 , as.Date("2020-01-01") ,
  "Calcium, dissolved"      ,                     0 , "mg/L"      ,

  "NA_HCO3"                 , as.Date("2020-01-01") ,
  "Magnesium, dissolved"    ,                     0 , "mg/L"      ,

  "NA_HCO3"                 , as.Date("2020-01-01") ,
  "Sodium, dissolved"       ,                   100 , "mg/L"      ,

  "NA_HCO3"                 , as.Date("2020-01-01") ,
  "Potassium, dissolved"    ,                     0 , "mg/L"      ,

  "NA_HCO3"                 , as.Date("2020-01-01") ,
  "Alkalinity, total (lab)" ,                   100 , "mg/L"      ,

  "NA_HCO3"                 , as.Date("2020-01-01") ,
  "Sulfate, total"          ,                     0 , "mg/L"      ,

  "NA_HCO3"                 , as.Date("2020-01-01") ,
  "Chloride, total"         ,                     0 , "mg/L"
)

test_durov <- env_schema(
  test_durov_raw,
  location = location_id,
  sample_date = sample_date,
  analyte = param_name,
  result = analysis_result,
  unit = default_unit
)


# ------------------------------------------------------------------------------
# Shared test helpers
# ------------------------------------------------------------------------------

durov_expected_endmembers <- function() {
  tibble::tribble(
    ~location_id  , ~durov_x      , ~durov_y ,
    ~durov_x_plot , ~durov_y_plot ,

    "CA_CL"       ,            50 ,        0 , 150 ,  0 ,
    "CA_HCO3"     ,             0 ,        0 , 100 ,  0 ,
    "NA_CL"       ,            50 ,       50 , 150 , 50 ,
    "NA_HCO3"     ,             0 ,       50 , 100 , 50
  )
}


durov_point_layers <- function(plot) {
  Filter(
    function(layer) {
      inherits(layer$geom, "GeomPoint")
    },
    plot$layers
  )
}


# ==============================================================================
# 1. End-member coordinates
# ==============================================================================

test_that("Durov end members follow perpendicular projection convention", {
  actual <- durov_data(test_durov) |>
    dplyr::select(
      location_id,
      durov_x,
      durov_y,
      durov_x_plot,
      durov_y_plot
    ) |>
    dplyr::arrange(location_id)

  expected <- durov_expected_endmembers() |>
    dplyr::arrange(location_id)

  expect_equal(
    actual$location_id,
    expected$location_id
  )

  for (column in c(
    "durov_x",
    "durov_y",
    "durov_x_plot",
    "durov_y_plot"
  )) {
    expect_equal(
      actual[[column]],
      expected[[column]],
      tolerance = 1e-10
    )
  }
})


test_that("Durov square coordinates remain within boundaries", {
  df <- durov_data(test_durov)

  geometry <- .durov_geometry_spec()

  expect_true(
    all(
      df$durov_x_plot >= geometry$square_xmin &
        df$durov_x_plot <= geometry$square_xmax
    )
  )

  expect_true(
    all(
      df$durov_y_plot >= geometry$square_ymin &
        df$durov_y_plot <= geometry$square_ymax
    )
  )
})


test_that("Durov normalized and plotting coordinates agree", {
  df <- durov_data(test_durov)

  geometry <- .durov_geometry_spec()

  expect_equal(
    df$durov_x_plot,
    geometry$square_xmin +
      geometry$square_size * df$durov_x / 100,
    tolerance = 1e-10
  )

  expect_equal(
    df$durov_y_plot,
    geometry$square_ymin +
      geometry$square_size * df$durov_y / 100,
    tolerance = 1e-10
  )
})

test_that("Durov validator detects incorrect normalized coordinates", {
  df <- durov_data(test_durov)

  df$durov_x[1] <-
    df$durov_x[1] + 5

  expect_error(
    .validate_durov_projection(df),
    "inconsistent"
  )
})

# ==============================================================================
# 2. Cation triangle
# ==============================================================================

test_that("Durov cation end members map to expected vertices", {
  geometry <- .durov_geometry_spec()

  result <- .calculate_durov_cation(
    calcium = c(100, 0, 0),
    magnesium = c(0, 100, 0),
    sodium_potassium = c(0, 0, 100)
  )

  expect_equal(
    result$cation_x,
    c(
      geometry$square_xmin,
      geometry$square_xmin,
      geometry$square_xmin -
        geometry$triangle_height
    ),
    tolerance = 1e-10
  )

  expect_equal(
    result$cation_y,
    c(
      geometry$square_ymin,
      geometry$square_ymax,
      geometry$square_ymin +
        geometry$square_size / 2
    ),
    tolerance = 1e-10
  )

  expect_equal(
    result$cation_calcium_pct,
    c(100, 0, 0)
  )

  expect_equal(
    result$cation_magnesium_pct,
    c(0, 100, 0)
  )

  expect_equal(
    result$cation_sodium_potassium_pct,
    c(0, 0, 100)
  )
})


test_that("Durov mixed cation compositions are normalized", {
  result <- .calculate_durov_cation(
    calcium = 50,
    magnesium = 25,
    sodium_potassium = 25
  )

  expect_equal(
    result$cation_calcium_pct,
    50
  )

  expect_equal(
    result$cation_magnesium_pct,
    25
  )

  expect_equal(
    result$cation_sodium_potassium_pct,
    25
  )

  expect_equal(
    result$cation_x,
    100 - 12.5 * sqrt(3),
    tolerance = 1e-10
  )

  expect_equal(
    result$cation_y,
    37.5,
    tolerance = 1e-10
  )
})


# ==============================================================================
# 3. Anion triangle
# ==============================================================================

test_that("Durov anion end members map to expected vertices", {
  geometry <- .durov_geometry_spec()

  result <- .calculate_durov_anion(
    bicarbonate = c(100, 0, 0),
    sulfate = c(0, 100, 0),
    chloride = c(0, 0, 100)
  )

  expect_equal(
    result$anion_x,
    c(
      geometry$square_xmin,
      geometry$square_xmax,
      geometry$square_xmin +
        geometry$square_size / 2
    ),
    tolerance = 1e-10
  )

  expect_equal(
    result$anion_y,
    c(
      geometry$square_ymax,
      geometry$square_ymax,
      geometry$square_ymax +
        geometry$triangle_height
    ),
    tolerance = 1e-10
  )

  expect_equal(
    result$anion_bicarbonate_pct,
    c(100, 0, 0)
  )

  expect_equal(
    result$anion_sulfate_pct,
    c(0, 100, 0)
  )

  expect_equal(
    result$anion_chloride_pct,
    c(0, 0, 100)
  )
})


test_that("Durov mixed anion compositions are normalized", {
  result <- .calculate_durov_anion(
    bicarbonate = 25,
    sulfate = 25,
    chloride = 50
  )

  expect_equal(
    result$anion_bicarbonate_pct,
    25
  )

  expect_equal(
    result$anion_sulfate_pct,
    25
  )

  expect_equal(
    result$anion_chloride_pct,
    50
  )

  expect_equal(
    result$anion_x,
    150,
    tolerance = 1e-10
  )

  expect_equal(
    result$anion_y,
    100 + 25 * sqrt(3),
    tolerance = 1e-10
  )
})


# ==============================================================================
# 4. Projection consistency
# ==============================================================================

test_that("Durov square is the intersection of ternary projections", {
  df <- durov_data(test_durov)

  expect_equal(
    df$durov_x_plot,
    df$anion_x,
    tolerance = 1e-10
  )

  expect_equal(
    df$durov_y_plot,
    df$cation_y,
    tolerance = 1e-10
  )
})


test_that("Durov projection validator accepts consistent coordinates", {
  df <- durov_data(test_durov)

  expect_no_error(
    .validate_durov_projection(df)
  )
})


test_that("Durov projection validator rejects inconsistent coordinates", {
  df <- durov_data(test_durov)

  df$durov_x_plot[1] <-
    df$durov_x_plot[1] + 10

  expect_error(
    .validate_durov_projection(df),
    "inconsistent"
  )
})


test_that("Durov mixed compositions have known projection coordinates", {
  cations <- .calculate_durov_cation(
    calcium = 50,
    magnesium = 25,
    sodium_potassium = 25
  )

  anions <- .calculate_durov_anion(
    bicarbonate = 25,
    sulfate = 25,
    chloride = 50
  )

  expected_x <- 100 + 25 + 50 / 2
  expected_y <- 25 + 25 / 2

  expect_equal(
    expected_x,
    150
  )

  expect_equal(
    expected_y,
    37.5
  )

  expect_equal(
    anions$anion_x,
    expected_x,
    tolerance = 1e-10
  )

  expect_equal(
    cations$cation_y,
    expected_y,
    tolerance = 1e-10
  )
})


test_that("Durov projection validation checks tolerance", {
  df <- durov_data(test_durov)

  expect_error(
    .validate_durov_projection(
      df,
      tolerance = -1
    ),
    "tolerance"
  )

  expect_error(
    .validate_durov_projection(
      df,
      tolerance = NA_real_
    ),
    "tolerance"
  )
})


# ==============================================================================
# 5. Shared geometry
# ==============================================================================

test_that("Durov geometry specification is consistent", {
  geometry <- .durov_geometry_spec()

  expect_equal(
    geometry$square_xmax -
      geometry$square_xmin,
    geometry$square_size
  )

  expect_equal(
    geometry$square_ymax -
      geometry$square_ymin,
    geometry$square_size
  )

  expect_equal(
    geometry$triangle_height,
    50 * sqrt(3)
  )
})


test_that("Durov square has correct dimensions", {
  framework <- .durov_framework()

  geometry <- .durov_geometry_spec()

  expect_equal(
    range(framework$square$x),
    c(
      geometry$square_xmin,
      geometry$square_xmax
    )
  )

  expect_equal(
    range(framework$square$y),
    c(
      geometry$square_ymin,
      geometry$square_ymax
    )
  )

  expect_equal(
    nrow(framework$field_labels),
    9L
  )
})


test_that("Durov square is divided into nine equal fields", {
  framework <- .durov_framework()

  geometry <- .durov_geometry_spec()

  expected_v <- geometry$square_xmin +
    c(1, 2) * geometry$square_size / 3

  expected_h <- geometry$square_ymin +
    c(1, 2) * geometry$square_size / 3

  expect_equal(
    framework$square_grid_v$x,
    expected_v
  )

  expect_equal(
    framework$square_grid_h$y,
    expected_h
  )

  expect_setequal(
    framework$field_labels$label,
    as.character(1:9)
  )
})


# ==============================================================================
# 6. Percentage labels
# ==============================================================================

test_that("Durov percentage labels are finite", {
  labels <- .durov_percentage_labels(
    interval = 20
  )

  expect_equal(
    nrow(labels),
    16L
  )

  expect_setequal(
    unique(labels$axis),
    c(
      "calcium",
      "magnesium",
      "bicarbonate",
      "sulfate"
    )
  )

  expect_true(
    all(is.finite(labels$x))
  )

  expect_true(
    all(is.finite(labels$y))
  )
})


test_that("Durov percentage labels support alternative intervals", {
  labels <- .durov_percentage_labels(
    interval = 25
  )

  expect_equal(
    nrow(labels),
    12L
  )

  expect_setequal(
    unique(labels$percentage),
    c(25, 50, 75)
  )
})


test_that("Durov rejects invalid percentage intervals", {
  for (interval in c(
    -1,
    0,
    100,
    101,
    NA_real_
  )) {
    expect_error(
      .durov_percentage_labels(
        interval = interval
      )
    )
  }
})


test_that("Durov calcium labels decrease toward Na + K", {
  labels <- .durov_percentage_labels(
    interval = 20
  ) |>
    dplyr::filter(
      axis == "calcium"
    ) |>
    dplyr::arrange(percentage)

  expect_equal(
    labels$label,
    c("80%", "60%", "40%", "20%")
  )
})


test_that("Durov magnesium labels increase toward Mg", {
  labels <- .durov_percentage_labels(
    interval = 20
  ) |>
    dplyr::filter(
      axis == "magnesium"
    ) |>
    dplyr::arrange(percentage)

  expect_equal(
    labels$label,
    c("20%", "40%", "60%", "80%")
  )
})


test_that("Durov bicarbonate labels decrease toward chloride", {
  labels <- .durov_percentage_labels(
    interval = 20
  ) |>
    dplyr::filter(
      axis == "bicarbonate"
    ) |>
    dplyr::arrange(percentage)

  expect_equal(
    labels$label,
    c("80%", "60%", "40%", "20%")
  )
})


test_that("Durov sulfate labels increase toward sulfate", {
  labels <- .durov_percentage_labels(
    interval = 20
  ) |>
    dplyr::filter(
      axis == "sulfate"
    ) |>
    dplyr::arrange(percentage)

  expect_equal(
    labels$label,
    c("20%", "40%", "60%", "80%")
  )
})


# ==============================================================================
# 7. Plot presentation
# ==============================================================================

test_that("Durov theme is valid", {
  expect_s3_class(
    .theme_durov(),
    "theme"
  )
})


test_that("Durov square labels render valid plotmath", {
  p <- .add_durov_square_labels(
    ggplot2::ggplot()
  )

  expect_s3_class(
    p,
    "ggplot"
  )

  expect_no_error(
    ggplot2::ggplotGrob(p)
  )
})


test_that("Durov supports configurable presentation", {
  p <- durov_plot(
    test_durov,
    show_grid = FALSE,
    show_field_numbers = FALSE,
    show_percentage_labels = TRUE,
    grid_interval = 25
  )

  expect_s3_class(
    p,
    "ggplot"
  )

  expect_no_error(
    ggplot2::ggplotGrob(p)
  )
})


test_that("Durov uses consistent point sizes", {
  p <- durov_plot(
    test_durov,
    point_size = 4
  )

  point_layers <- durov_point_layers(p)

  expect_length(
    point_layers,
    3L
  )

  expect_true(
    all(
      vapply(
        point_layers,
        function(layer) {
          identical(
            layer$aes_params$size,
            4
          )
        },
        logical(1)
      )
    )
  )
})


# ==============================================================================
# 8. Projection lines
# ==============================================================================

test_that("Durov projection lines are horizontal and vertical", {
  df <- durov_data(test_durov)

  links <- .durov_projection_lines(df)

  expect_equal(
    nrow(links),
    2L * nrow(df)
  )

  cation_links <- links |>
    dplyr::filter(
      component == "cation"
    )

  anion_links <- links |>
    dplyr::filter(
      component == "anion"
    )

  expect_equal(
    cation_links$y,
    cation_links$yend,
    tolerance = 1e-10
  )

  expect_equal(
    anion_links$x,
    anion_links$xend,
    tolerance = 1e-10
  )

  expect_equal(
    cation_links$xend,
    df$durov_x_plot,
    tolerance = 1e-10
  )

  expect_equal(
    anion_links$yend,
    df$durov_y_plot,
    tolerance = 1e-10
  )
})


test_that("Durov projection lines omit incomplete coordinates", {
  df <- durov_data(test_durov)

  df$durov_x_plot[1] <- NA_real_

  links <- .durov_projection_lines(df)

  expect_equal(
    nrow(links),
    2L * (nrow(df) - 1L)
  )

  expect_true(
    all(
      is.finite(
        unlist(
          links[c(
            "x",
            "y",
            "xend",
            "yend"
          )]
        )
      )
    )
  )
})


test_that("Durov projection lines render", {
  p <- durov_plot(
    test_durov,
    show_composition_links = TRUE
  )

  expect_s3_class(
    p,
    "ggplot"
  )

  expect_no_error(
    ggplot2::ggplotGrob(p)
  )
})


test_that("Durov renders without projection lines", {
  p <- durov_plot(
    test_durov,
    show_composition_links = FALSE
  )

  expect_no_error(
    ggplot2::ggplotGrob(p)
  )
})


# ==============================================================================
# 9. Incomplete chemistry
# ==============================================================================

test_that("Durov reports incomplete major-ion chemistry", {
  incomplete <- test_durov_raw |>
    dplyr::filter(
      !(location_id == "CA_CL" &
        param_name == "Calcium, dissolved")
    )

  schema <- env_schema(
    incomplete,
    location = location_id,
    sample_date = sample_date,
    analyte = param_name,
    result = analysis_result,
    unit = default_unit
  )

  expect_warning(
    result <- durov_data(schema),
    "insufficient major-ion chemistry"
  )

  affected <- result |>
    dplyr::filter(
      location_id == "CA_CL"
    )

  expect_true(
    any(
      !is.finite(
        affected$durov_x_plot
      ) |
        !is.finite(
          affected$durov_y_plot
        )
    )
  )
})


# ==============================================================================
# 10. Full plot rendering
# ==============================================================================

test_that("Durov diagram renders all presentation options", {
  p <- durov_plot(
    test_durov,
    show_grid = TRUE,
    show_field_numbers = TRUE,
    show_percentage_labels = TRUE,
    show_composition_links = TRUE,
    grid_interval = 20,
    point_size = 3
  )

  expect_s3_class(
    p,
    "ggplot"
  )

  expect_no_error(
    ggplot2::ggplotGrob(p)
  )
})
