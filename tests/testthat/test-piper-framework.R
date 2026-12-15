test_that("Piper framework contains three diagrams", {
  framework <- manager:::.piper_framework()

  expect_setequal(
    unique(framework$diagram),
    c(
      "cation",
      "anion",
      "diamond"
    )
  )

  expect_equal(
    nrow(framework),
    10L
  )
})

test_that("Piper triangle geometry is equilateral", {
  framework <- manager:::.piper_framework()

  triangles <- framework |>
    dplyr::filter(
      diagram %in%
        c(
          "cation",
          "anion"
        )
    )

  lengths <- sqrt(
    (triangles$xend - triangles$x)^2 +
      (triangles$yend - triangles$y)^2
  )

  expect_equal(
    lengths,
    rep(100, 6),
    tolerance = 1e-8
  )
})

test_that("Piper diamond has correct vertices", {
  framework <- manager:::.piper_framework()

  diamond <- framework |>
    dplyr::filter(
      diagram == "diamond"
    )

  expect_equal(
    min(diamond$x),
    60
  )

  expect_equal(
    max(diamond$x),
    160
  )

  expect_equal(
    min(diamond$y),
    10 * sqrt(3),
    tolerance = 1e-8
  )

  expect_equal(
    max(diamond$y),
    110 * sqrt(3),
    tolerance = 1e-8
  )
})

test_that("Piper gridlines stay within diagram bounds", {
  geometry <- manager:::.piper_geometry(
    grid_interval = 20
  )

  grid <- dplyr::bind_rows(
    geometry$cation_grid,
    geometry$anion_grid,
    geometry$diamond_grid
  )

  expect_true(
    all(is.finite(grid$x))
  )

  expect_true(
    all(is.finite(grid$y))
  )

  expect_true(
    all(is.finite(grid$xend))
  )

  expect_true(
    all(is.finite(grid$yend))
  )

  expect_true(
    all(grid$x >= 0)
  )

  expect_true(
    all(grid$xend <= 220)
  )
})

test_that("Piper grid interval is validated", {
  expect_error(
    manager:::.piper_geometry(0)
  )

  expect_error(
    manager:::.piper_geometry(100)
  )

  expect_error(
    manager:::.piper_geometry(-10)
  )

  expect_error(
    manager:::.piper_geometry(NA_real_)
  )
})

test_that("Piper chemical labels parse successfully", {
  labels <- c(
    "Ca^{\"2+\"}",
    "Mg^{\"2+\"}",
    "Na^{\"+\"} + K^{\"+\"}",
    "Cl^{\"-\"}",
    "HCO[3]^{\"-\"}",
    "SO[4]^{\"2-\"}",
    "SO[4]^{\"2-\"} + Cl^{\"-\"}",
    "Ca^{\"2+\"} + Mg^{\"2+\"}"
  )

  for (label in labels) {
    expect_no_error(
      parse(text = label)
    )
  }
})

test_that("Piper diamond gridlines terminate on diamond boundaries", {
  grid <- .piper_diamond_grid(
    interval = 20
  )

  center_x <- 110
  center_y <- 60 * sqrt(3)

  half_width <- 50
  half_height <- 50 * sqrt(3)

  boundary_value <- function(x, y) {
    abs(x - center_x) / half_width + abs(y - center_y) / half_height
  }

  expect_equal(
    boundary_value(
      grid$x,
      grid$y
    ),
    rep(1, nrow(grid)),
    tolerance = 1e-10
  )

  expect_equal(
    boundary_value(
      grid$xend,
      grid$yend
    ),
    rep(1, nrow(grid)),
    tolerance = 1e-10
  )
})

test_that("Piper diamond gridlines have correct slopes", {
  grid <- .piper_diamond_grid(
    interval = 20
  )

  slopes <- (grid$yend - grid$y) / (grid$xend - grid$x)

  expect_equal(
    abs(slopes),
    rep(
      sqrt(3),
      nrow(grid)
    ),
    tolerance = 1e-10
  )
})

test_that("Piper diamond grid contains two complete line families", {
  grid <- .piper_diamond_grid(
    interval = 20
  )

  expect_equal(
    nrow(grid),
    8L
  )

  expect_equal(
    sum(grid$component == "cation"),
    4L
  )

  expect_equal(
    sum(grid$component == "anion"),
    4L
  )
})

test_that("Piper percentage labels contain all diagram axes", {
  labels <- .piper_percentage_labels(
    grid_interval = 20
  )

  expect_equal(
    nrow(labels),
    40L
  )

  expect_equal(
    sum(labels$diagram == "cation"),
    12L
  )

  expect_equal(
    sum(labels$diagram == "anion"),
    12L
  )

  expect_equal(
    sum(labels$diagram == "diamond"),
    16L
  )
})

test_that("Piper percentage labels match grid intervals", {
  labels <- .piper_percentage_labels(
    grid_interval = 20
  )

  expect_setequal(
    unique(
      as.numeric(labels$label)
    ),
    c(
      20,
      40,
      60,
      80
    )
  )
})

test_that("Piper percentage labels support alternative intervals", {
  labels <- .piper_percentage_labels(
    grid_interval = 25
  )

  expect_equal(
    nrow(labels),
    30L
  )

  expect_setequal(
    unique(
      as.numeric(labels$label)
    ),
    c(
      25,
      50,
      75
    )
  )
})

test_that("Piper percentage labels have finite coordinates", {
  labels <- .piper_percentage_labels(
    grid_interval = 20
  )

  expect_true(
    all(is.finite(labels$x))
  )

  expect_true(
    all(is.finite(labels$y))
  )

  expect_true(
    all(is.finite(labels$angle))
  )
})

test_that("Piper percentage labels validate grid intervals", {
  expect_error(
    .piper_percentage_labels(0)
  )

  expect_error(
    .piper_percentage_labels(100)
  )

  expect_error(
    .piper_percentage_labels(-10)
  )

  expect_error(
    .piper_percentage_labels(NA_real_)
  )
})

test_that("Piper diamond percentage labels lie outside the diamond", {
  labels <- .piper_percentage_labels(
    grid_interval = 20
  ) |>
    dplyr::filter(
      diagram == "diamond"
    )

  boundary_value <- function(x, y) {
    abs(x - 110) /
      50 +
      abs(y - 60 * sqrt(3)) /
        (50 * sqrt(3))
  }

  expect_true(
    all(
      boundary_value(
        labels$x,
        labels$y
      ) >
        1
    )
  )
})

test_that("Piper triangle percentage labels lie outside triangle boundaries", {
  labels <- .piper_percentage_labels(
    grid_interval = 20
  ) |>
    dplyr::filter(
      diagram %in%
        c(
          "cation",
          "anion"
        )
    )

  h <- 50 * sqrt(3)

  inside_triangle <- function(x, y, offset) {
    xx <- x - offset

    y >= 0 &
      y <= sqrt(3) * xx &
      y <= sqrt(3) * (100 - xx)
  }

  expect_false(
    any(
      inside_triangle(
        labels$x[labels$diagram == "cation"],
        labels$y[labels$diagram == "cation"],
        0
      )
    )
  )

  expect_false(
    any(
      inside_triangle(
        labels$x[labels$diagram == "anion"],
        labels$y[labels$diagram == "anion"],
        120
      )
    )
  )
})

test_that("Piper percentage labels retain expected values", {
  labels <- .piper_percentage_labels(
    grid_interval = 20
  )

  expect_setequal(
    unique(
      as.numeric(labels$label)
    ),
    c(20, 40, 60, 80)
  )

  expect_equal(
    nrow(labels),
    40L
  )
})

test_that("Piper label offsets support vectorized coordinates", {
  out <- .offset_piper_label(
    x = c(20, 40, 60, 80),
    y = rep(0, 4),
    dx = -100,
    dy = 0,
    center_x = 50,
    center_y = 20,
    distance = 5
  )

  expect_equal(
    nrow(out),
    4L
  )

  expect_equal(
    out$x,
    c(20, 40, 60, 80)
  )

  expect_equal(
    out$y,
    rep(-5, 4)
  )

  expect_true(
    all(is.finite(out$x))
  )

  expect_true(
    all(is.finite(out$y))
  )
})
