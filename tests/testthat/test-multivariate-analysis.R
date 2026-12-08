multivariate_data <- gw |>
  dplyr::filter(
    param_name %in%
      c(
        "Arsenic, dissolved",
        "Boron, dissolved",
        "Calcium, dissolved",
        "Magnesium, dissolved",
        "Potassium, dissolved",
        "Fluoride, dissolved",
        "Chloride, total",
        "Sulfate, total"
      )
  )


test_that("matrix_data returns raw and scaled matrices", {
  pca <- pca_analysis(
    multivariate_data
  )

  expect_true(
    is.matrix(
      matrix_data(pca)
    )
  )

  expect_true(
    is.matrix(
      matrix_data(
        pca,
        scaled = FALSE
      )
    )
  )

  expect_equal(
    dim(
      matrix_data(pca)
    ),
    dim(
      matrix_data(
        pca,
        scaled = FALSE
      )
    )
  )
})

test_that("row_data returns row metadata", {
  pca <- pca_analysis(
    multivariate_data
  )

  out <- row_data(
    pca
  )

  expect_s3_class(
    out,
    "data.frame"
  )

  expect_gt(
    nrow(out),
    0
  )
})

test_that("feature_data returns feature metadata", {
  pca <- pca_analysis(
    multivariate_data
  )

  out <- feature_data(
    pca
  )

  expect_true(
    "feature" %in%
      names(out)
  )

  expect_equal(
    nrow(out),
    ncol(
      matrix_data(
        pca,
        scaled = FALSE
      )
    )
  )
})

#-------------------------------------------------------------------------------
# Principal Component Analysis
#-------------------------------------------------------------------------------
test_that("pca_loadings_plot fails for invalid component", {
  pca <- pca_analysis(multivariate_data)

  expect_error(
    pca_loadings_plot(
      pca,
      component = 999
    )
  )
})

test_that("pca_analysis returns pca_analysis object", {
  out <- pca_analysis(
    multivariate_data
  )

  expect_s3_class(
    out,
    "pca_analysis"
  )

  expect_s3_class(
    out,
    "multivariate_analysis"
  )
})

test_that("scores returns principal component scores", {
  pca <- pca_analysis(
    multivariate_data
  )

  out <- scores(
    pca
  )

  expect_s3_class(
    out,
    "tbl_df"
  )

  expect_true(
    all(
      grepl(
        "^PC",
        names(out)[-1]
      )
    )
  )
})

test_that("analysis_loadings returns PCA loadings", {
  pca <- pca_analysis(
    multivariate_data
  )

  out <- analysis_loadings(
    pca
  )

  expect_true(
    "feature" %in%
      names(out)
  )

  expect_true(
    "PC1" %in%
      names(out)
  )
})

test_that("variance_explained sums to one", {
  pca <- pca_analysis(
    multivariate_data
  )

  out <- variance_explained(
    pca
  )

  expect_equal(
    sum(
      out$proportion
    ),
    1,
    tolerance = 1e-8
  )
})

test_that("summary.pca_analysis returns expected columns", {
  pca <- pca_analysis(
    multivariate_data
  )

  out <- summary(
    pca
  )

  expect_true(
    all(
      c(
        "component",
        "variance",
        "proportion",
        "cumulative"
      ) %in%
        names(out)
    )
  )
})

#-------------------------------------------------------------------------------
# Principal Component Analysis Plots
#-------------------------------------------------------------------------------

test_that("plot.pca_analysis returns ggplot", {
  pca <- pca_analysis(
    multivariate_data
  )

  out <- plot(
    pca
  )

  expect_s3_class(
    out,
    "ggplot"
  )
})

test_that("biplot.pca_analysis returns ggplot", {
  pca <- pca_analysis(
    multivariate_data
  )

  out <- biplot(
    pca
  )

  expect_s3_class(
    out,
    "ggplot"
  )
})

test_that("scree_plot returns ggplot", {
  pca <- pca_analysis(
    multivariate_data
  )

  expect_s3_class(
    scree_plot(pca),
    "ggplot"
  )
})

test_that("pca_loadings_plot returns ggplot", {
  pca <- pca_analysis(
    multivariate_data
  )

  expect_s3_class(
    pca_loadings_plot(
      pca
    ),
    "ggplot"
  )
})

test_that("pca_loading_crossplot returns ggplot", {
  pca <- pca_analysis(
    multivariate_data
  )

  expect_s3_class(
    pca_loading_crossplot(
      pca
    ),
    "ggplot"
  )
})

#-------------------------------------------------------------------------------
# Factor Analysis
#-------------------------------------------------------------------------------

test_that("factor_analysis returns factor_analysis object", {
  fa <- factor_analysis(
    multivariate_data,
    factors = 2
  )

  expect_s3_class(
    fa,
    "factor_analysis"
  )
})

test_that("factor loadings are returned", {
  fa <- factor_analysis(
    multivariate_data,
    factors = 2
  )

  out <- analysis_loadings(
    fa
  )

  expect_true(
    "feature" %in%
      names(out)
  )

  expect_equal(
    nrow(out),
    ncol(
      matrix_data(
        fa,
        scaled = FALSE
      )
    )
  )
})

test_that("factor scores return tibble", {
  fa <- factor_analysis(
    multivariate_data,
    factors = 2
  )

  out <- scores(
    fa
  )

  expect_s3_class(
    out,
    "tbl_df"
  )
})

#-------------------------------------------------------------------------------
# Cluster Analysis
#-------------------------------------------------------------------------------

test_that("cluster_analysis returns cluster_analysis object", {
  out <- cluster_analysis(
    multivariate_data
  )

  expect_s3_class(
    out,
    "cluster_analysis"
  )
})

test_that("assign_clusters returns cluster assignments", {
  hc <- cluster_analysis(
    multivariate_data
  )

  out <- assign_clusters(
    hc,
    k = 3
  )

  expect_true(
    "cluster" %in%
      names(out)
  )

  expect_equal(
    nrow(out),
    nrow(
      row_data(hc)
    )
  )
})

test_that("cluster_summary returns expected columns", {
  hc <- cluster_analysis(
    multivariate_data
  )

  out <- cluster_summary(
    hc,
    k = 3
  )

  expect_named(
    out,
    c(
      "cluster",
      "n",
      "proportion"
    )
  )
})

test_that("cluster_centers returns centers", {
  hc <- cluster_analysis(
    multivariate_data
  )

  out <- cluster_centers(
    hc,
    k = 3
  )

  expect_true(
    "cluster" %in%
      names(out)
  )

  expect_true(
    "n" %in%
      names(out)
  )
})

test_that("cluster_plot returns ggplot", {
  hc <- cluster_analysis(
    multivariate_data
  )

  expect_s3_class(
    cluster_plot(
      hc,
      k = 3
    ),
    "ggplot"
  )
})

#-------------------------------------------------------------------------------
# Correlation Analysis
#-------------------------------------------------------------------------------
test_that("correlation_matrix is symmetric", {
  pca <- pca_analysis(
    multivariate_data
  )

  corr <- correlation_matrix(
    pca
  )

  expect_equal(
    corr,
    t(corr)
  )
})

test_that("tidy_correlation_matrix returns long format", {
  pca <- pca_analysis(
    multivariate_data
  )

  out <- tidy_correlation_matrix(
    pca
  )

  expect_named(
    out,
    c(
      "variable_1",
      "variable_2",
      "correlation"
    )
  )
})

test_that("correlation_plot returns ggplot", {
  pca <- pca_analysis(
    multivariate_data
  )

  expect_s3_class(
    correlation_plot(
      pca
    ),
    "ggplot"
  )
})

test_that("biplot requires two components", {
  pca <- pca_analysis(multivariate_data)

  expect_error(
    biplot(
      pca,
      components = 1
    )
  )
})

test_that("cluster_summary rejects invalid k", {
  hc <- cluster_analysis(multivariate_data)

  expect_error(
    cluster_summary(
      hc,
      k = 0
    )
  )
})

test_that("factor_analysis rejects too many factors", {
  expect_error(
    factor_analysis(
      multivariate_data,
      factors = 999
    )
  )
})
