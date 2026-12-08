#' Variable Loadings
#'
#' Returns variable loadings from a multivariate analysis.
#'
#' @param x Analysis object.
#' @param ... Additional arguments.
#'
#' @export
analysis_loadings <- function(
  x,
  ...
) {
  UseMethod("analysis_loadings")
}

#' @export
analysis_loadings.pca_analysis <- function(
  x,
  ...
) {
  loadings_tbl <- tibble::as_tibble(
    x$prcomp$rotation,
    rownames = "feature"
  )

  fd <- feature_data(x)

  if (!is.null(fd)) {
    loadings_tbl <- dplyr::left_join(
      fd,
      loadings_tbl,
      by = "feature"
    )
  }

  loadings_tbl
}


#' @export
biplot.pca_analysis <- function(
  x,
  components = c(1, 2),
  ...
) {
  if (length(components) != 2L) {
    rlang::abort(
      "`components` must contain two PCs."
    )
  }
  scores_tbl <- tibble::as_tibble(
    x$prcomp$x,
    rownames = ".id"
  )

  loadings_tbl <- analysis_loadings(
    x
  )

  pc_x <- paste0(
    "PC",
    components[1]
  )

  pc_y <- paste0(
    "PC",
    components[2]
  )

  scores_scale <- max(
    abs(scores_tbl[[pc_x]]),
    abs(scores_tbl[[pc_y]])
  )

  loadings_scale <- max(
    abs(loadings_tbl[[pc_x]]),
    abs(loadings_tbl[[pc_y]])
  )

  arrow_scale <- 0.8 *
    scores_scale /
    loadings_scale

  ggplot2::ggplot() +

    ggplot2::geom_point(
      data = scores_tbl,
      ggplot2::aes(
        x = .data[[pc_x]],
        y = .data[[pc_y]]
      ),
      alpha = 0.6
    ) +

    ggplot2::geom_segment(
      data = loadings_tbl,
      ggplot2::aes(
        x = 0,
        y = 0,
        xend = .data[[pc_x]] * arrow_scale,
        yend = .data[[pc_y]] * arrow_scale
      ),
      arrow = grid::arrow()
    ) +

    ggplot2::geom_text(
      data = loadings_tbl,
      ggplot2::aes(
        x = .data[[pc_x]] * arrow_scale,
        y = .data[[pc_y]] * arrow_scale,
        label = feature
      ),
      size = 3
    ) +

    ggplot2::theme_minimal() +

    ggplot2::labs(
      title = "PCA Biplot"
    )
}

#' Scree Plot
#'
#' @export
scree_plot <- function(
  x,
  ...
) {
  UseMethod("scree_plot")
}

#' @export
scree_plot.pca_analysis <- function(
  x,
  ...
) {
  variance <- variance_explained(
    x
  )

  ggplot2::ggplot(
    variance,
    ggplot2::aes(
      component,
      proportion
    )
  ) +
    ggplot2::geom_col() +
    ggplot2::geom_line(
      ggplot2::aes(
        group = 1
      )
    ) +
    ggplot2::geom_point() +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      y = "Variance Explained",
      x = "Principal Component",
      title = "Scree Plot"
    )
}

#' Correlation Matrix
#'
#' @param x Analysis object.
#' @param ... Additional arguments.
#'
#' @export
correlation_matrix <- function(
  x,
  ...
) {
  UseMethod("correlation_matrix")
}

#' @export
correlation_matrix.multivariate_analysis <- function(
  x,
  use = "pairwise.complete.obs",
  method = "pearson",
  scaled = FALSE,
  ...
) {
  matrix <- matrix_data(
    x,
    scaled = scaled
  )

  stats::cor(
    matrix,
    use = use,
    method = method
  )
}

#' @export
tidy_correlation_matrix <- function(
  x,
  ...
) {
  corr <- correlation_matrix(
    x,
    ...
  )

  corr |>
    as.data.frame() |>
    tibble::rownames_to_column(
      "variable_1"
    ) |>
    tidyr::pivot_longer(
      -variable_1,
      names_to = "variable_2",
      values_to = "correlation"
    )
}

#' @export
variance_explained <- function(
  x,
  ...
) {
  UseMethod("variance_explained")
}

#' @export
variance_explained.pca_analysis <- function(
  x,
  ...
) {
  variance <- x$prcomp$sdev^2

  tibble::tibble(
    component = paste0(
      "PC",
      seq_along(variance)
    ),
    variance = variance,
    proportion = variance / sum(variance),
    cumulative = cumsum(
      variance / sum(variance)
    )
  )
}

#' Correlation Plot
#'
#' @export
correlation_plot <- function(
  x,
  ...
) {
  UseMethod("correlation_plot")
}

#' @export
correlation_plot.multivariate_analysis <- function(
  x,
  scaled = FALSE,
  ...
) {
  corr <- correlation_matrix(
    x,
    scaled = scaled
  )

  corr |>
    as.data.frame() |>
    tibble::rownames_to_column(
      "variable_1"
    ) |>
    tidyr::pivot_longer(
      -variable_1,
      names_to = "variable_2",
      values_to = "correlation"
    ) |>
    ggplot2::ggplot(
      ggplot2::aes(
        variable_1,
        variable_2,
        fill = correlation
      )
    ) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_gradient2(
      low = "#b2182b",
      mid = "white",
      high = "#2166ac",
      midpoint = 0,
      limits = c(-1, 1)
    ) +
    ggplot2::coord_equal() +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(
        angle = 45,
        hjust = 1
      )
    ) +
    ggplot2::labs(
      title = "Correlation Matrix"
    )
}

#' Cluster Summary
#'
#' Summarize hierarchical cluster assignments.
#'
#' @param x Cluster analysis object.
#' @param k Number of clusters.
#' @param ... Additional arguments.
#'
#' @export
cluster_summary <- function(
  x,
  ...
) {
  UseMethod("cluster_summary")
}


#' @export
cluster_summary.cluster_analysis <- function(
  x,
  k,
  ...
) {
  .validate_positive_integer(
    k,
    "k"
  )

  membership <- stats::cutree(
    x$hclust,
    k = k
  )

  tibble::tibble(
    cluster = membership
  ) |>
    dplyr::count(
      cluster,
      name = "n"
    ) |>
    dplyr::mutate(
      proportion = n / sum(n)
    ) |>
    dplyr::arrange(
      cluster
    )
}

#' Cluster Centers
#'
#' Compute cluster mean values.
#'
#' @param x Cluster analysis object.
#' @param k Number of clusters.
#' @param scaled Use scaled matrix.
#' @param ... Additional arguments.
#'
#' @export
cluster_centers <- function(
  x,
  ...
) {
  UseMethod("cluster_centers")
}


#' @export
cluster_centers.cluster_analysis <- function(
  x,
  k,
  scaled = FALSE,
  ...
) {
  .validate_positive_integer(
    k,
    "k"
  )

  membership <- stats::cutree(
    x$hclust,
    k = k
  )

  matrix <- matrix_data(
    x,
    scaled = scaled
  )

  tibble::as_tibble(
    matrix
  ) |>
    dplyr::mutate(
      cluster = membership
    ) |>
    dplyr::group_by(
      cluster
    ) |>
    dplyr::summarise(
      n = dplyr::n(),
      dplyr::across(
        where(is.numeric),
        ~ mean(.x, na.rm = TRUE)
      ),
      .groups = "drop"
    )
}

#' Assign Clusters
#'
#' Returns observation-level cluster assignments.
#'
#' @param x Cluster analysis object.
#' @param k Number of clusters.
#' @param ... Additional arguments.
#'
#' @export
assign_clusters <- function(
  x,
  ...
) {
  UseMethod("assign_clusters")
}

#' @export
assign_clusters.cluster_analysis <- function(
  x,
  k,
  ...
) {
  .validate_positive_integer(
    k,
    "k"
  )

  assignments <- stats::cutree(
    x$hclust,
    k = k
  )

  dplyr::bind_cols(
    row_data(x),
    tibble::tibble(
      cluster = assignments
    )
  )
}

#' Principal Components Analysis
#'
#' @export
pca_analysis <- function(
  df,
  ...
) {
  UseMethod("pca_analysis")
}

#' @export
pca_analysis.env_schema <- function(
  df,
  result_col = analysis_result_var(df),
  center = TRUE,
  scale = TRUE,
  impute_method = "median",
  ...
) {
  built <- .build_multivariate_matrix(
    df = df,
    result_col = result_col
  )

  matrix_raw <- built$matrix

  matrix <- matrix_raw |>
    .impute_multivariate_matrix(
      method = impute_method
    ) |>
    .scale_multivariate_matrix(
      center = center,
      scale = scale
    )

  pca <- stats::prcomp(
    matrix,
    center = FALSE,
    scale. = FALSE
  )

  new_pca_analysis(
    prcomp = pca,
    matrix_raw = matrix_raw,
    matrix = matrix,
    row_data = built$row_data,
    feature_data = built$feature_data,
    metadata = list(
      result_col = result_col,
      center = center,
      scale = scale,
      imputation = impute_method
    )
  )
}

#' Factor Analysis
#'
#' @export
factor_analysis <- function(
  df,
  ...
) {
  UseMethod("factor_analysis")
}

#' @export
factor_analysis.env_schema <- function(
  df,
  factors = 2,
  rotation = "varimax",
  result_col = analysis_result_var(df),
  impute_method = "median",
  ...
) {
  .validate_positive_integer(
    factors,
    "factors"
  )

  built <- .build_multivariate_matrix(
    df = df,
    result_col = result_col
  )

  matrix_raw <- built$matrix

  matrix <- matrix_raw |>
    .impute_multivariate_matrix(
      method = impute_method
    ) |>
    .scale_multivariate_matrix()

  fa <- stats::factanal(
    x = matrix,
    factors = factors,
    rotation = rotation,
    scores = "regression"
  )

  new_factor_analysis(
    factanal = fa,
    matrix_raw = matrix_raw,
    matrix = matrix,
    row_data = built$row_data,
    feature_data = built$feature_data,
    metadata = list(
      result_col = result_col,
      factors = factors,
      rotation = rotation,
      imputation = impute_method
    )
  )
}

#' @export
cluster_analysis <- function(
  df,
  ...
) {
  UseMethod(
    "cluster_analysis"
  )
}

#' @export
cluster_analysis.env_schema <- function(
  df,
  result_col = analysis_result_var(df),
  scale = TRUE,
  center = TRUE,
  distance_method = "euclidean",
  linkage_method = "complete",
  impute_method = "median"
) {
  built <- .build_multivariate_matrix(
    df = df,
    result_col = result_col
  )

  matrix_raw <- built$matrix

  matrix <- matrix_raw |>
    .impute_multivariate_matrix(
      method = impute_method
    ) |>
    .scale_multivariate_matrix(
      center = center,
      scale = scale
    )

  distance <- .calculate_distance_matrix(
    matrix,
    method = distance_method
  )

  hc <- .perform_hclust(
    distance_matrix = distance,
    linkage = linkage_method
  )

  new_cluster_analysis(
    hclust = hc,
    matrix_raw = matrix_raw,
    matrix = matrix,
    distance = distance,
    row_data = built$row_data,
    feature_data = built$feature_data,
    metadata = list(
      result_col = result_col,
      center = center,
      scale = scale,
      distance_method = distance_method,
      linkage_method = linkage_method,
      imputation = impute_method,
      observations = nrow(matrix),
      variables = ncol(matrix)
    )
  )
}

# -------------------------------------------------------------------------
# Matrix Preparation
# -------------------------------------------------------------------------

#' Build multivariate analysis matrix
#'
#' @keywords internal
#' @noRd
.build_multivariate_matrix <- function(
  df,
  result_col,
  id_cols = NULL,
  names_from = NULL
) {
  if (inherits(df, "env_schema")) {
    validate_env_schema(
      df
    )

    if (is.null(id_cols)) {
      id_cols <- c(
        location_var(df),
        sample_date_var(df)
      )
    }

    if (is.null(names_from)) {
      names_from <- ".analyte_label"
    }
  } else {
    .validate_required_cols(
      df,
      c(
        result_col,
        id_cols,
        names_from
      )
    )
  }

  wide <- df |>
    dplyr::group_by(
      dplyr::across(
        dplyr::all_of(
          c(id_cols, names_from)
        )
      )
    ) |>
    dplyr::summarise(
      value = dplyr::first(
        .data[[result_col]]
      ),
      .groups = "drop"
    ) |>
    tidyr::pivot_wider(
      names_from = dplyr::all_of(
        names_from
      ),
      values_from = value
    )

  matrix_cols <- setdiff(
    names(wide),
    id_cols
  )

  matrix <- wide |>
    dplyr::select(
      dplyr::all_of(
        matrix_cols
      )
    ) |>
    as.matrix()

  row_ids <- wide |>
    dplyr::select(
      dplyr::all_of(
        id_cols
      )
    )

  rownames(matrix) <- apply(
    row_ids,
    1,
    paste,
    collapse = " | "
  )

  .validate_multivariate_matrix(
    matrix
  )

  feature_data <- tibble::tibble(
    feature = colnames(matrix)
  )

  list(
    matrix = matrix,
    row_data = row_ids,
    feature_data = feature_data
  )
}


# -------------------------------------------------------------------------
# Missing Data
# -------------------------------------------------------------------------

#' Impute multivariate matrix
#'
#' @keywords internal
#' @noRd
.impute_multivariate_matrix <- function(
  x,
  method = c(
    "none",
    "median",
    "mean"
  )
) {
  method <- rlang::arg_match(
    method
  )

  if (method == "none") {
    return(x)
  }

  if (!anyNA(x)) {
    return(x)
  }

  for (j in seq_len(ncol(x))) {
    idx <- is.na(
      x[, j]
    )

    if (!any(idx)) {
      next
    }

    value <- switch(
      method,

      median = stats::median(
        x[, j],
        na.rm = TRUE
      ),

      mean = mean(
        x[, j],
        na.rm = TRUE
      )
    )

    x[idx, j] <- value
  }

  x
}


# -------------------------------------------------------------------------
# Scaling
# -------------------------------------------------------------------------

#' Scale multivariate matrix
#'
#' @keywords internal
#' @noRd
.scale_multivariate_matrix <- function(
  x,
  center = TRUE,
  scale = TRUE
) {
  .validate_multivariate_matrix(
    x
  )

  scale(
    x,
    center = center,
    scale = scale
  )
}


# -------------------------------------------------------------------------
# Distance Calculation
# -------------------------------------------------------------------------

#' Calculate distance matrix
#'
#' @keywords internal
#' @noRd
.calculate_distance_matrix <- function(
  x,
  method = c(
    "euclidean",
    "maximum",
    "manhattan",
    "canberra",
    "binary",
    "minkowski"
  )
) {
  method <- rlang::arg_match(
    method
  )

  .validate_multivariate_matrix(
    x,
    allow_missing = FALSE
  )

  stats::dist(
    x,
    method = method
  )
}


# -------------------------------------------------------------------------
# Hierarchical Clustering
# -------------------------------------------------------------------------

#' Perform hierarchical clustering
#'
#' @keywords internal
#' @noRd
.perform_hclust <- function(
  distance_matrix,
  linkage = c(
    "complete",
    "average",
    "single",
    "ward.D",
    "ward.D2",
    "mcquitty",
    "median",
    "centroid"
  )
) {
  linkage <- rlang::arg_match(
    linkage
  )

  stats::hclust(
    d = distance_matrix,
    method = linkage
  )
}

# -------------------------------------------------------------------------
# Constructors
# -------------------------------------------------------------------------

new_multivariate_analysis <- function(
  method,
  matrix_raw,
  matrix,
  distance = NULL,
  row_data = NULL,
  feature_data = NULL,
  metadata = list(),
  extras = list(),
  subclass
) {
  .validate_multivariate_matrix(
    matrix_raw
  )

  .validate_multivariate_matrix(
    matrix
  )

  object <- structure(
    c(
      list(
        method = method,
        matrix_raw = matrix_raw,
        matrix = matrix,
        distance = distance,
        row_data = row_data,
        feature_data = feature_data,
        metadata = metadata
      ),
      extras
    ),
    class = c(
      subclass,
      "multivariate_analysis",
      "manager_result"
    )
  )

  validate_multivariate_analysis(
    object
  )

  object
}

# -------------------------------------------------------------------------
# Accessors
# -------------------------------------------------------------------------

#' Extract Analysis Matrix
#'
#' @param x Analysis object.
#' @param scaled Return transformed matrix.
#' @param ... Additional arguments.
#'
#' @export
matrix_data <- function(
  x,
  scaled = TRUE,
  ...
) {
  UseMethod("matrix_data")
}


#' @export
matrix_data.multivariate_analysis <- function(
  x,
  scaled = TRUE,
  ...
) {
  if (isTRUE(scaled)) {
    return(x$matrix)
  }

  x$matrix_raw
}

#' @export
row_data <- function(
  x,
  ...
) {
  UseMethod("row_data")
}

#' @export
feature_data <- function(
  x,
  ...
) {
  UseMethod("feature_data")
}

#' @export
feature_data.multivariate_analysis <- function(
  x,
  ...
) {
  x$feature_data
}

#' @export
row_data.multivariate_analysis <- function(
  x,
  ...
) {
  x$row_data
}


#' Extract Distance Matrix
#'
#' @param x Analysis object.
#' @param ... Additional arguments.
#'
#' @export
distance_matrix <- function(
  x,
  ...
) {
  UseMethod("distance_matrix")
}


#' @export
distance_matrix.multivariate_analysis <- function(
  x,
  ...
) {
  x$distance
}


#' Analysis Metadata
#'
#' @param x Analysis object.
#' @param ... Additional arguments.
#'
#' @export
multivariate_analysis_metadata <- function(
  x,
  ...
) {
  UseMethod("multivariate_analysis_metadata")
}


#' @export
multivariate_analysis_metadata.multivariate_analysis <- function(
  x,
  ...
) {
  x$metadata
}


# -------------------------------------------------------------------------
# Methods
# -------------------------------------------------------------------------

#' @export
print.multivariate_analysis <- function(
  x,
  ...
) {
  cat(
    "<",
    class(x)[1],
    ">\n",
    sep = ""
  )

  cat(
    "Method:",
    x$method,
    "\n"
  )

  cat(
    "Observations:",
    nrow(x$matrix),
    "\n"
  )

  cat(
    "Features:",
    ncol(x$matrix),
    "\n"
  )

  invisible(x)
}


#' @export
summary.multivariate_analysis <- function(
  object,
  ...
) {
  validate_multivariate_analysis(
    object
  )

  list(
    method = object$method,
    observations = nrow(object$matrix),
    features = ncol(object$matrix),
    metadata = object$metadata
  )
}


#' @export
tidy.multivariate_analysis <- function(
  x,
  ...
) {
  tibble::as_tibble(
    matrix_data(
      x,
      scaled = FALSE
    ),
    rownames = ".id"
  )
}


# -------------------------------------------------------------------------
# Hierarchical Clustering
# -------------------------------------------------------------------------

new_cluster_analysis <- function(
  hclust,
  matrix_raw,
  matrix,
  distance,
  row_data = NULL,
  feature_data = NULL,
  metadata = list()
) {
  if (!inherits(hclust, "hclust")) {
    rlang::abort(
      "`hclust` must inherit from class 'hclust'."
    )
  }

  new_multivariate_analysis(
    method = "hierarchical_clustering",
    matrix_raw = matrix_raw,
    matrix = matrix,
    distance = distance,
    row_data = row_data,
    feature_data = feature_data,
    metadata = metadata,
    extras = list(
      hclust = hclust
    ),
    subclass = "cluster_analysis"
  )
}


#' Cut Hierarchical Clusters
#'
#' @param x Cluster analysis object.
#' @param ... Additional arguments.
#'
#' @export
cut_clusters <- function(
  x,
  ...
) {
  UseMethod("cut_clusters")
}


#' @export
cut_clusters.cluster_analysis <- function(
  x,
  k,
  ...
) {
  .validate_positive_integer(
    k,
    "k"
  )

  tibble::tibble(
    label = x$hclust$labels,
    cluster = stats::cutree(
      tree = x$hclust,
      k = k
    )
  )
}


#' Cluster Plot
#'
#' @export
cluster_plot <- function(
  x,
  ...
) {
  UseMethod("cluster_plot")
}

#' @export
cluster_plot.cluster_analysis <- function(
  x,
  k,
  ...
) {
  .validate_positive_integer(
    k,
    "k"
  )

  memberships <- stats::cutree(
    x$hclust,
    k = k
  )

  if (ncol(x$matrix) < 2) {
    rlang::abort(
      "At least two variables are required."
    )
  }

  plot_data <- tibble::as_tibble(
    x$matrix,
    rownames = ".id"
  ) |>
    dplyr::mutate(
      cluster = factor(
        memberships
      )
    )

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data[[names(plot_data)[2]]],
      y = .data[[names(plot_data)[3]]],
      color = cluster
    )
  ) +
    ggplot2::geom_point(
      size = 2
    ) +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      title = "Cluster Assignments"
    )
}


# -------------------------------------------------------------------------
# PCA
# -------------------------------------------------------------------------

new_pca_analysis <- function(
  prcomp,
  matrix_raw,
  matrix,
  row_data = NULL,
  feature_data = NULL,
  metadata = list()
) {
  if (!inherits(prcomp, "prcomp")) {
    rlang::abort(
      "`prcomp` must inherit from class 'prcomp'."
    )
  }

  new_multivariate_analysis(
    method = "principal_components_analysis",
    matrix_raw = matrix_raw,
    matrix = matrix,
    row_data = row_data,
    feature_data = feature_data,
    metadata = metadata,
    extras = list(
      prcomp = prcomp
    ),
    subclass = "pca_analysis"
  )
}

#' PCA Loadings Plot
#'
#' Visualize PCA variable loadings.
#'
#' @param x PCA analysis object.
#' @param ... Additional arguments.
#'
#' @export
pca_loadings_plot <- function(
  x,
  ...
) {
  UseMethod("pca_loadings_plot")
}

#' @export
pca_loadings_plot.pca_analysis <- function(
  x,
  component = 1,
  top_n = NULL,
  absolute = TRUE,
  reorder = TRUE,
  ...
) {
  .validate_positive_integer(
    component,
    "component"
  )

  loadings_tbl <- analysis_loadings(
    x
  )

  pc_col <- paste0(
    "PC",
    component
  )

  if (!pc_col %in% names(loadings_tbl)) {
    rlang::abort(
      sprintf(
        "Component '%s' does not exist.",
        pc_col
      )
    )
  }

  plot_data <- loadings_tbl |>
    dplyr::transmute(
      feature,
      loading = .data[[pc_col]],
      magnitude = abs(
        .data[[pc_col]]
      )
    )

  if (!is.null(top_n)) {
    .validate_positive_integer(
      top_n,
      "top_n"
    )

    plot_data <- plot_data |>
      dplyr::slice_max(
        order_by = magnitude,
        n = min(
          top_n,
          nrow(plot_data)
        )
      )
  }

  if (reorder) {
    plot_data <- plot_data |>
      dplyr::arrange(
        loading
      )

    plot_data$feature <- factor(
      plot_data$feature,
      levels = plot_data$feature
    )
  }

  fill_var <- if (absolute) {
    "magnitude"
  } else {
    "loading"
  }

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = feature,
      y = loading,
      fill = .data[[fill_var]]
    )
  ) +

    ggplot2::geom_col() +

    ggplot2::coord_flip() +

    ggplot2::theme_minimal() +

    ggplot2::labs(
      title = paste(
        "PCA Loadings:",
        pc_col
      ),
      x = NULL,
      y = "Loading"
    )
}

#' PCA Loading Crossplot
#'
#' @export
pca_loading_crossplot <- function(
  x,
  ...
) {
  UseMethod("pca_loading_crossplot")
}

#' @export
pca_loading_crossplot.pca_analysis <- function(
  x,
  components = c(1, 2),
  ...
) {
  if (length(components) != 2L) {
    rlang::abort(
      "`components` must contain two PCs."
    )
  }

  loadings_tbl <- analysis_loadings(
    x
  )

  pc_x <- paste0(
    "PC",
    components[1]
  )

  pc_y <- paste0(
    "PC",
    components[2]
  )

  ggplot2::ggplot(
    loadings_tbl,
    ggplot2::aes(
      x = .data[[pc_x]],
      y = .data[[pc_y]]
    )
  ) +

    ggplot2::geom_hline(
      yintercept = 0,
      linewidth = 0.3
    ) +

    ggplot2::geom_vline(
      xintercept = 0,
      linewidth = 0.3
    ) +

    ggplot2::geom_point(
      size = 2
    ) +

    ggplot2::geom_text(
      ggplot2::aes(
        label = feature
      ),
      nudge_y = 0.02
    ) +

    ggplot2::theme_minimal() +

    ggplot2::labs(
      title = "PCA Loadings",
      x = pc_x,
      y = pc_y
    )
}

# -------------------------------------------------------------------------
# Factor Analysis
# -------------------------------------------------------------------------

new_factor_analysis <- function(
  factanal,
  matrix_raw,
  matrix,
  row_data = NULL,
  feature_data = NULL,
  metadata = list()
) {
  if (!inherits(factanal, "factanal")) {
    rlang::abort(
      "`factanal` must inherit from class 'factanal'."
    )
  }

  new_multivariate_analysis(
    method = "factor_analysis",
    matrix_raw = matrix_raw,
    matrix = matrix,
    row_data = row_data,
    feature_data = feature_data,
    metadata = metadata,
    extras = list(
      factanal = factanal
    ),
    subclass = "factor_analysis"
  )
}

#' @export
analysis_loadings.factor_analysis <- function(
  x,
  ...
) {
  loadings_tbl <- tibble::as_tibble(
    unclass(
      x$factanal$loadings
    ),
    rownames = "feature"
  )

  fd <- feature_data(x)

  if (!is.null(fd)) {
    loadings_tbl <- dplyr::left_join(
      fd,
      loadings_tbl,
      by = "feature"
    )
  }

  loadings_tbl
}

#' @export
scores <- function(
  x,
  ...
) {
  UseMethod("scores")
}

#' @export
scores.pca_analysis <- function(
  x,
  ...
) {
  tibble::as_tibble(
    x$prcomp$x,
    rownames = ".id"
  )
}


#' @export
summary.pca_analysis <- function(
  object,
  ...
) {
  sdev <- object$prcomp$sdev

  variance <- sdev^2

  pct <- variance /
    sum(variance)

  tibble::tibble(
    component = seq_along(pct),
    variance = variance,
    proportion = pct,
    cumulative = cumsum(pct)
  )
}


#' @export
plot.pca_analysis <- function(
  x,
  components = c(1, 2),
  ...
) {
  if (length(components) != 2L) {
    rlang::abort(
      "`components` must contain two PCs."
    )
  }

  scores_tbl <- tibble::as_tibble(
    x$prcomp$x,
    rownames = ".id"
  )

  pc_x <- paste0(
    "PC",
    components[1]
  )

  pc_y <- paste0(
    "PC",
    components[2]
  )

  ggplot2::ggplot(
    scores_tbl,
    ggplot2::aes(
      x = .data[[pc_x]],
      y = .data[[pc_y]]
    )
  ) +
    ggplot2::geom_point(
      size = 2
    ) +
    ggplot2::labs(
      x = pc_x,
      y = pc_y,
      title = "Principal Components Analysis"
    ) +
    ggplot2::theme_minimal()
}

#' @export
scores.factor_analysis <- function(
  x,
  ...
) {
  if (is.null(x$factanal$scores)) {
    return(NULL)
  }

  tibble::as_tibble(
    x$factanal$scores,
    rownames = ".id"
  )
}


#' @export
summary.factor_analysis <- function(
  object,
  ...
) {
  object$factanal
}


#' @export
plot.factor_analysis <- function(
  x,
  ...
) {
  stats::loadings(
    x$factanal
  ) |>
    print(...)

  invisible(x)
}
