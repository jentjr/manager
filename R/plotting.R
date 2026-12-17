#' Environmental Time Series Plot
#'
#' Creates time-series plots for environmental monitoring data.
#'
#' `series_plot()` is an S3 generic that supports both raw data
#' frames and `env_schema` objects.
#'
#' For data frames, environmental column mappings must be supplied.
#' For `env_schema` objects, mapped schema fields are used automatically.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' If `layout = "analyte"`, a named list of ggplot objects,
#' one per analyte.
#'
#' If `layout = "location"`, a named list of ggplot objects,
#' one per location.
#'
#' If `layout = "combined"`, a single ggplot object.
#'
#' @examples
#' data(gw)
#'
#' plots <- series_plot(gw)
#'
#' names(plots)
#'
#' plots[[1]]
#'
#' @export
series_plot <- function(df, ...) {
  UseMethod("series_plot")
}

#' @rdname series_plot
#'
#' @param location Location identifier column.
#' @param sample_date Sample date column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param reporting_flag Reporting qualifier column.
#' @param reporting_limit Reporting limit column.
#' @param detection_limit Detection limit column.
#'
#' @details
#' For data frames, `series_plot()` first converts the supplied
#' data to an `env_schema` object using the specified column mappings
#' and then dispatches to [series_plot.env_schema()].
#'
#' @export
series_plot.data.frame <- function(
  df,
  location,
  sample_date,
  analyte,
  result,
  unit = NULL,
  reporting_flag = NULL,
  reporting_limit = NULL,
  detection_limit = NULL,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    sample_date = {{ sample_date }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    reporting_flag = {{ reporting_flag }},
    reporting_limit = {{ reporting_limit }},
    detection_limit = {{ detection_limit }}
  )

  series_plot(
    df,
    ...
  )
}

#' @rdname series_plot
#'
#' @param scale Facet scaling behavior passed to
#' [ggplot2::facet_wrap()]. One of `"fixed"`, `"free"`,
#' `"free_x"`, or `"free_y"`.
#'
#' @param scale_y_trans Transformation applied to the y-axis.
#' One of `"identity"`, `"log"`, `"log10"`, `"log2"`,
#' `"log1p"`, `"sqrt"`, `"reverse"`, `"reciprocal"`,
#' `"exp"`, `"boxcox"`, `"logit"`, `"probit"`,
#' `"probability"`, `"atanh"`, or `"asn"`.
#'
#' @param trend Trend line method. One of
#' `"none"`, `"lm"`, `"loess"`, `"gam"`, or `"mann_kendall"`.
#'
#' @param trend_ci Logical. If `TRUE`, confidence intervals are
#' displayed for supported trend models.
#'
#' @param trend_conf_level Confidence level used when
#' `trend_ci = TRUE`.
#'
#' @param trend_label Trend annotation format. One of
#' `"none"`, `"compact"`, or `"full"`.
#'
#' @param trend_label_sig_only Logical. If `TRUE`, trend labels
#' are displayed only for statistically significant trends.
#'
#' @param background Optional length-two Date vector
#' (start date and end date) defining the background
#' monitoring period to be shaded on the plot.
#'
#' @param standards Logical. If `TRUE`, applicable analytical
#' standards are displayed.
#'
#' @param short_name Logical. If `TRUE`, analyte titles use
#' short analyte labels when available.
#'
#' @param point_size Point size for plotted observations.
#'
#' @param ncol Number of facet columns.
#'
#' @param layout Plot layout. One of `"combined"`, `"analyte"`, or `"location"`.
#'
#' @details
#' `series_plot()` produces time-series visualizations of
#' environmental analytical results.
#'
#' Data are grouped by analyte and location and displayed as
#' chronological sampling records.
#'
#' In `"combined"` mode, all analytes are displayed on a single plot
#' using color to distinguish analytes.
#'
#' Non-detect observations are automatically distinguished from
#' detected observations using symbol shape.
#'
#' Optional trend lines, trend annotations, analytical standards,
#' and background periods may be added to aid interpretation.
#'
#' For `env_schema` objects, analyte, result, sample_date, unit,
#' detection status, and location information are obtained
#' directly from schema mappings and standardized analytical
#' fields.
#'
#' @section Plot Layout Types:
#'
#' \describe{
#'   \item{analyte}{
#'   Produces a separate plot for each analyte.
#'   }
#'
#'   \item{location}{
#'   Produces a separate plot for each location.
#'   }
#'
#'   \item{combined}{
#'   Produces a single plot containing all analytes with
#'   analytes distinguished by color.
#'   }
#' }
#'
#' @section Trend Analysis:
#'
#' Several trend-fitting options are available:
#'
#' \describe{
#'
#'   \item{none}{
#'   No trend line is added.
#'   }
#'
#'   \item{lm}{
#'   Linear regression trend.
#'   }
#'
#'   \item{loess}{
#'   Locally weighted smooth trend.
#'   }
#'
#'   \item{gam}{
#'   Generalized additive model smooth.
#'   }
#'
#'   \item{mann_kendall}{
#'   Mann-Kendall trend test with associated annotation.
#'   }
#' }
#'
#' @section Detection Status:
#'
#' Detected and non-detect observations are displayed using
#' different point symbols. Detection status is obtained from
#' standardized censoring information contained in the
#' `env_schema` object.
#'
#' @section Schema-aware Plotting:
#'
#' For `env_schema` objects, `series_plot()` automatically uses:
#'
#' \itemize{
#'   \item the mapped sample_date field;
#'   \item the mapped location field;
#'   \item the mapped analyte field;
#'   \item standardized analysis results;
#'   \item standardized analysis units;
#'   \item standardized censoring indicators.
#' }
#'
#' This allows plots to be generated consistently regardless of
#' original source column names.
#'
#' @section Validation:
#'
#' Input arguments are validated for:
#'
#' \itemize{
#'   \item supported facet scaling options;
#'   \item supported y-axis transformations;
#'   \item supported trend-fitting methods;
#'   \item presence of observations available for plotting.
#' }
#'
#' @examples
#' data(gw)
#'
#' plots <- series_plot(gw)
#'
#' names(plots)
#'
#' plots[[1]]
#'
#' series_plot(
#'   gw,
#'   trend = "lm"
#' )
#'
#' series_plot(
#'   gw,
#'   trend = "mann_kendall",
#'   trend_label = "compact"
#' )
#'
#' series_plot(
#'   gw,
#'   layout = "location"
#' )
#'
#' series_plot(
#'   gw,
#'   scale_y_trans = "log10"
#' )
#'
#' series_plot(
#'   gw,
#'   background = as.POSIXct(
#'     c(
#'       "2010-01-01",
#'       "2012-12-31"
#'     )
#'   )
#' )
#'
#' series_plot(
#'   gw,
#'   standards = TRUE
#' )
#'
#' @export
series_plot.env_schema <- function(
  df,
  result_col = analysis_result_var(df),
  scale = "free",
  scale_y_trans = "identity",
  trend = "none",
  trend_ci = FALSE,
  trend_conf_level = 0.95,
  trend_label = c(
    "none",
    "compact",
    "full"
  ),
  trend_label_sig_only = TRUE,
  background = NULL,
  standards = TRUE,
  short_name = FALSE,
  point_size = 3,
  ncol = NULL,
  layout = c(
    "analyte",
    "location",
    "combined"
  ),
  ...
) {
  validate_env_schema(df)

  if (nrow(df) == 0) {
    rlang::abort(
      "No observations available to plot."
    )
  }

  location_col <- location_var(df)
  analyte_col <- analyte_var(df)

  layout <- match.arg(layout)

  split_var <- switch(
    layout,
    analyte = analyte_col,
    location = location_col,
    combined = NULL
  )

  facet_var <- switch(
    layout,
    analyte = location_col,
    location = analyte_col,
    combined = location_col
  )

  trend_label <- match.arg(trend_label)

  valid_scales <- c(
    "fixed",
    "free",
    "free_x",
    "free_y"
  )

  .validate_choice(scale, valid_scales, "scale")

  valid_scale_y_trans <- c(
    "asn",
    "atanh",
    "boxcox",
    "exp",
    "identity",
    "log",
    "log10",
    "log1p",
    "log2",
    "logit",
    "probability",
    "probit",
    "reciprocal",
    "reverse",
    "sqrt"
  )

  .validate_choice(scale_y_trans, valid_scale_y_trans, "scale_y_trans")

  valid_trends <- c(
    "none",
    "lm",
    "loess",
    "gam",
    "mann_kendall"
  )

  .validate_choice(trend, valid_trends, "trend")

  plot_df <- .prepare_series_data(df)

  if (layout %in% c("analyte", "location")) {
    return(
      split(
        plot_df,
        plot_df[[split_var]]
      ) |>
        purrr::imap(
          ~ {
            trend_data <- .prepare_trend_plot_data(
              df = .x,
              result_col = result_col,
              trend = trend,
              trend_label = trend_label,
              trend_label_sig_only = trend_label_sig_only,
              trend_conf_level = trend_conf_level
            )

            .build_series_base(
              .x,
              result_col = result_col,
              scale = scale,
              scale_y_trans = scale_y_trans,
              trend = trend,
              trend_ci = trend_ci,
              trend_conf_level = trend_conf_level,
              trend_label = trend_label,
              trend_label_sig_only = trend_label_sig_only,
              background = background,
              standards = standards,
              short_name = short_name,
              point_size = point_size,
              ncol = ncol,
              layout = layout,
              facet_var = facet_var,
              trend_data = trend_data
            )
          }
        )
    )
  }

  trend_data <- .prepare_trend_plot_data(
    df = plot_df,
    result_col = result_col,
    trend = trend,
    trend_label = trend_label,
    trend_label_sig_only = trend_label_sig_only,
    trend_conf_level = trend_conf_level
  )

  .build_series_base(
    df = plot_df,
    result_col = result_col,
    facet_var = facet_var,
    scale = scale,
    scale_y_trans = scale_y_trans,
    trend = trend,
    trend_ci = trend_ci,
    trend_conf_level = trend_conf_level,
    trend_label = trend_label,
    trend_label_sig_only = trend_label_sig_only,
    background = background,
    standards = standards,
    short_name = short_name,
    point_size = point_size,
    ncol = ncol,
    layout = layout,
    trend_data = trend_data
  )
}

#' Helper function for plotting time series
#'
#' @noRd
.build_series_base <- function(
  df,
  result_col = analysis_result_var(df),
  scale = "free",
  scale_y_trans = "identity",
  trend = "none",
  trend_ci = FALSE,
  trend_conf_level = 0.95,
  trend_label = c(
    "none",
    "compact",
    "full"
  ),
  trend_label_sig_only = TRUE,
  background = NULL,
  standards = TRUE,
  short_name = FALSE,
  point_size = 3,
  ncol = NULL,
  layout = "combined",
  facet_var,
  trend_data = NULL
) {
  sample_date_col <- sample_date_var(df)

  location_col <- location_var(df)

  analyte_col <- analyte_var(df)

  trend_label <- match.arg(trend_label)

  if (layout == "combined") {
    standards <- FALSE
  }

  units <- unique(
    stats::na.omit(
      analysis_unit(df)
    )
  )

  if (identical(result_col, analysis_result_var(df))) {
    y_label <- "Analysis Result"

    if (length(units) == 1) {
      y_label <- paste0(
        y_label,
        " (",
        units,
        ")"
      )
    }
  } else {
    y_label <- tools::toTitleCase(
      gsub("^\\.", "", result_col)
    )
  }

  if (scale_y_trans != "identity") {
    y_label <- paste(
      y_label,
      paste0(
        "Scale: ",
        scale_y_trans
      ),
      sep = "\n"
    )
  }

  mapping <-
    if (layout == "combined") {
      ggplot2::aes(
        x = .data[[sample_date_col]],
        y = .data[[result_col]],
        colour = .data[[analyte_col]],
        group = .trend_group
      )
    } else {
      ggplot2::aes(
        x = .data[[sample_date_col]],
        y = .data[[result_col]]
      )
    }

  p <- ggplot2::ggplot(
    df,
    mapping
  ) +
    ggplot2::geom_path(
      linewidth = 0.4
    ) +
    ggplot2::geom_point(
      ggplot2::aes(
        shape = non_detect
      ),
      size = point_size
    ) +
    ggplot2::scale_shape_manual(
      name = "Detection",
      values = c(
        "Detected" = 16,
        "Non-detect" = 1
      )
    ) +
    ggplot2::scale_x_date(
      labels = scales::date_format("%Y"),
      expand = ggplot2::expansion(
        mult = c(0.01, 0.15)
      )
    ) +
    ggplot2::scale_y_continuous(
      trans = scale_y_trans,
      breaks = scales::pretty_breaks(),
      labels = prettyNum
    ) +
    ggplot2::labs(
      x = "Sample Date",
      y = y_label
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      plot.margin = grid::unit(
        c(1, 1, 1, 1),
        "lines"
      ),
      axis.title.x = ggplot2::element_text(
        size = 15,
        vjust = -0.3
      ),
      axis.title.y = ggplot2::element_text(
        size = 15,
        vjust = 0.3
      ),
      plot.title = ggplot2::element_text(
        hjust = 0.5
      )
    )

  if (layout == "combined") {
    p <- p +
      .scale_color_env() +
      ggplot2::guides(
        colour = ggplot2::guide_legend(
          title = "Analyte"
        ),
        shape = ggplot2::guide_legend(
          override.aes = list(
            linetype = 0
          )
        )
      )
  } else {
    p <- p +
      ggplot2::guides(
        colour = "none",
        shape = ggplot2::guide_legend(
          override.aes = list(
            linetype = 0
          )
        )
      )
  }

  p <- .add_trend(
    p = p,
    trend_data = trend_data,
    sample_date_col = sample_date_col,
    location_col = location_col,
    analyte_col = analyte_col,
    trend_ci = trend_ci,
    layout = layout
  )

  p <- p +
    ggplot2::facet_wrap(
      ggplot2::vars(!!rlang::sym(facet_var)),
      scales = scale,
      ncol = ncol
    )

  if (layout != "combined") {
    if (layout == "analyte") {
      plot_label <- dplyr::first(
        if (
          short_name &&
            ".short_analyte_label" %in% names(df)
        ) {
          stats::na.omit(df$.short_analyte_label)
        } else {
          stats::na.omit(df$.analyte_label)
        }
      )

      title_prefix <- "Analyte"
    } else {
      plot_label <- dplyr::first(
        stats::na.omit(
          df[[location_col]]
        )
      )

      title_prefix <- "Location"
    }

    p <- p +
      ggplot2::ggtitle(
        paste(
          title_prefix,
          ":",
          plot_label
        )
      )
  }

  if (
    !is.null(background) &&
      length(background) == 2 &&
      all(!is.na(background))
  ) {
    shaded_dates <- data.frame(
      xmin = as.Date(background[1]),
      xmax = as.Date(background[2]),
      ymin = -Inf,
      ymax = Inf,
      years = "Background"
    )

    p <- p +
      ggplot2::geom_rect(
        shaded_dates,
        mapping = ggplot2::aes(
          xmin = xmin,
          xmax = xmax,
          ymin = ymin,
          ymax = ymax,
          fill = years
        ),
        alpha = 0.3,
        inherit.aes = FALSE,
        fill = "lightblue"
      ) +
      ggplot2::guides(
        fill = ggplot2::guide_legend(
          title = "Date Ranges",
          override.aes = list(
            linetype = 0
          )
        )
      )
  }

  p <- .add_standards(
    plot = p,
    df = df,
    standards = standards
  )

  p
}

#' @keywords internal
#' @noRd
.prepare_series_data <- function(df) {
  sample_date_col <- sample_date_var(df)

  location_col <- location_var(df)

  analyte_col <- analyte_var(df)

  df |>

    dplyr::arrange(
      .data[[sample_date_col]]
    ) |>

    dplyr::mutate(
      non_detect = factor(
        dplyr::if_else(
          .censored %in% TRUE,
          "Non-detect",
          "Detected"
        ),
        levels = c(
          "Detected",
          "Non-detect"
        )
      ),

      .trend_group = interaction(
        .data[[location_col]],
        .data[[analyte_col]],
        drop = TRUE
      )
    )
}

#' Prepare Trend Data for Plots
#'
#' @noRd
.prepare_trend_plot_data <- function(
  df,
  result_col,
  trend,
  trend_label,
  trend_label_sig_only,
  trend_conf_level,
  censored_method = "auto"
) {
  if (identical(trend, "none")) {
    return(NULL)
  }

  trend_df <- .compute_group_trends(
    df = df,
    result_col = result_col,
    method = trend,
    censored_method = censored_method,
    conf.level = trend_conf_level
  )

  if (nrow(trend_df) == 0) {
    return(NULL)
  }

  labels <- NULL

  if (trend_label != "none") {
    labels <- .compute_group_labels(
      trend_df = trend_df,
      trend = trend,
      trend_label = trend_label,
      sample_date_col = sample_date_var(df),
      location_col = location_var(df),
      analyte_col = analyte_var(df),
      conf.level = trend_conf_level
    )

    if (
      trend_label_sig_only &&
        trend == "mann_kendall"
    ) {
      alpha <- 1 - trend_conf_level

      labels <- labels |>
        dplyr::filter(
          !is.na(.trend_p_value),
          .trend_p_value <= alpha
        )
    }
  }

  list(
    trend_df = trend_df,
    labels = labels
  )
}

#' Add Trend Layer to Plots
#'
#' @noRd
.add_trend <- function(
  p,
  trend_data,
  sample_date_col,
  location_col,
  analyte_col,
  trend_ci = FALSE,
  layout = "analyte"
) {
  if (is.null(trend_data)) {
    return(p)
  }

  trend_df <- trend_data$trend_df
  labels <- trend_data$labels

  if (layout != "combined") {
    if (
      trend_ci &&
        all(c("lwr", "upr") %in% names(trend_df))
    ) {
      p <- p +
        ggplot2::geom_ribbon(
          data = trend_df,
          ggplot2::aes(
            x = .data[[sample_date_col]],
            group = .data[[location_col]],
            ymin = lwr,
            ymax = upr
          ),
          fill = "red",
          alpha = 0.15,
          inherit.aes = FALSE
        )
    }

    p <- p +
      ggplot2::geom_line(
        data = trend_df,
        ggplot2::aes(
          x = .data[[sample_date_col]],
          y = fit,
          group = .data[[location_col]]
        ),
        colour = "red",
        linewidth = 1,
        inherit.aes = FALSE
      )

    if (
      !is.null(labels) &&
        nrow(labels) > 0
    ) {
      p <- p +
        ggplot2::geom_text(
          data = labels,
          ggplot2::aes(
            x = label_x,
            y = label_y,
            label = label
          ),
          colour = "red",
          size = 3,
          hjust = -0.05,
          inherit.aes = FALSE,
          show.legend = FALSE
        )
    }

    return(p)
  }

  if (
    trend_ci &&
      all(c("lwr", "upr") %in% names(trend_df))
  ) {
    p <- p +
      ggplot2::geom_ribbon(
        data = trend_df,
        ggplot2::aes(
          x = .data[[sample_date_col]],
          ymin = lwr,
          ymax = upr,
          group = interaction(
            .data[[location_col]],
            .data[[analyte_col]],
            drop = TRUE
          ),
          fill = .data[[analyte_col]]
        ),
        alpha = 0.15,
        colour = NA,
        inherit.aes = FALSE,
        show.legend = FALSE
      )
  }

  p <- p +
    ggplot2::geom_line(
      data = trend_df,
      ggplot2::aes(
        x = .data[[sample_date_col]],
        y = fit,
        group = interaction(
          .data[[location_col]],
          .data[[analyte_col]],
          drop = TRUE
        ),
        colour = .data[[analyte_col]]
      ),
      linewidth = 1,
      inherit.aes = FALSE
    )

  if (
    !is.null(labels) &&
      nrow(labels) > 0
  ) {
    p <- p +
      ggplot2::geom_text(
        data = labels,
        ggplot2::aes(
          x = label_x,
          y = label_y,
          label = label,
          colour = .data[[analyte_col]]
        ),
        size = 3,
        hjust = -0.05,
        inherit.aes = FALSE,
        show.legend = FALSE
      )
  }

  p
}

#' Environmental Boxplots
#'
#' Creates boxplots for environmental monitoring data. Boxplots are
#' generated separately for each analyte and display the distribution
#' of analytical results across sampling locations.
#'
#' The function is implemented as an S3 generic and supports both
#' raw data frames and `env_schema` objects.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @section Schema-aware plotting:
#'
#' `boxplot()` is schema-aware and relies on accessor functions rather
#' than hard-coded column names. Users are encouraged to convert raw
#' environmental datasets to `env_schema` objects prior to analysis
#' and visualization.
#'
#' @return
#' A named list of plots, with one plot generated for each analyte.
#' List names correspond to the analyte values in the mapped analyte
#' column.
#'
#' @examples
#' data(gw)
#'
#' plots <- boxplot(gw)
#'
#' names(plots)
#'
#' plots[[1]]
#'
#' data(gw_data)
#'
#' plots <- boxplot(
#'   gw_data,
#'   location = location_id,
#'   sample_date = sample_date,
#'   analyte = param_name,
#'   result = analysis_result
#' )
#'
#' @export
boxplot <- function(df, ...) {
  UseMethod("boxplot")
}

#' @rdname boxplot
#'
#' @param location Location column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param sample_date Sample date column.
#' @param reporting_flag Reporting qualifier column.
#' @param unit Reporting unit column.
#'
#' @details
#' For data frames, `boxplot()` first converts the input data to an
#' `env_schema` object using the supplied column mappings and then
#' dispatches to [boxplot.env_schema()].
#'
#' @export
boxplot.data.frame <- function(
  df,
  location,
  analyte,
  result,
  sample_date = NULL,
  reporting_flag = NULL,
  unit = NULL,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    sample_date = {{ sample_date }},
    reporting_flag = {{ reporting_flag }},
    unit = {{ unit }}
  )

  boxplot(df, ...)
}

.boxplot_build <- function(
  df,
  location,
  analyte,
  result,
  coef = 1.5,
  scale_y_trans = "identity",
  show_points = TRUE,
  fill = NULL,
  notch = TRUE,
  plot_ci = FALSE,
  standards = FALSE,
  point_size = 2,
  short_name = FALSE,
  coord_flip = FALSE,
  legend_title = NULL,
  explanation = NULL,
  add_explanation = FALSE
) {
  if (!is.null(fill) && is.null(legend_title)) {
    legend_title <- fill
  }

  df <- .prepare_boxplot_data(
    df = df
  )

  if (notch) {
    small_n <- df |>
      dplyr::count(.data[[location]]) |>
      dplyr::filter(n < 5)

    if (nrow(small_n) > 0) {
      rlang::warn(
        paste(
          "Some groups contain fewer than",
          "5 observations. Notched",
          "boxplots may be unreliable."
        )
      )
    }
  }

  title <- .get_plot_title(
    df = df,
    analyte = analyte,
    short_name = short_name
  )

  unit_lbl <- .get_unit_label(df)

  p <- .create_boxplot_base(
    df = df,
    x = location,
    y = result,
    fill = fill,
    scale_y_trans = scale_y_trans,
    unit_lbl = unit_lbl,
    title = title,
    legend_title = legend_title
  )

  p <- .add_boxplot_layers(
    plot = p,
    coef = coef,
    notch = notch,
    plot_ci = plot_ci,
    point_size = point_size
  )

  p <- .add_points(
    plot = p,
    show_points = show_points,
    point_size = point_size
  )

  p <- .add_standards(
    plot = p,
    df = df,
    standards = standards
  )

  if (!is.null(fill)) {
    p <- p +
      .scale_fill_env(
        name = legend_title
      )
  }

  if (coord_flip) {
    p <- p + ggplot2::coord_flip()
  }

  if (!add_explanation) {
    return(
      p +
        ggplot2::theme(
          legend.position = "right"
        )
    )
  }

  legend <- tryCatch(
    cowplot::get_legend(p),
    error = function(e) NULL
  )

  legend_panel <-
    if (is.null(legend)) {
      explanation
    } else {
      cowplot::plot_grid(
        explanation,
        legend,
        ncol = 1,
        rel_heights = c(1.5, 1)
      )
    }

  cowplot::plot_grid(
    p +
      ggplot2::theme(
        legend.position = "none"
      ),
    legend_panel,
    rel_widths = c(4, 1)
  )
}

#' @rdname boxplot
#'
#' @param coef Length of whiskers expressed as a multiple of the
#'   interquartile range.
#' @param scale_y_trans Transformation applied to the y-axis.
#' @param show_points Logical. If `TRUE`, individual observations are
#'   displayed using either a beeswarm or jittered scatter overlay.
#' @param fill Optional column name used to group and color boxplots.
#'   Must be supplied as a character string naming a column in `x`.
#' @param notch Logical. If `TRUE`, notched boxplots are produced.
#' @param plot_ci Logical. If `TRUE`, bootstrap confidence intervals
#'   for the mean are displayed.
#' @param standards Logical. If `TRUE`, applicable standards are
#'   displayed on the plot.
#' @param point_size Point size used for observations and summaries.
#' @param short_name Logical. If `TRUE`, titles use
#'   `short_analyte_label()` values when available; otherwise
#'   `analyte_label()` values are used.
#' @param coord_flip Logical. If `TRUE`, axes are flipped.
#' @param legend_title Optional legend title.
#' @param add_explanation Logical. If `TRUE`, an explanatory panel
#'   describing boxplot components is added.
#'
#' @section env_schema Method:
#'
#' Analyte grouping is determined by the mapped analyte variable,
#' not by internal standardized analyte metadata columns.
#'
#' For `env_schema` objects, `boxplot()` automatically uses the
#' schema mappings and standardized analytical fields:
#'
#' \itemize{
#'   \item the mapped location field
#'   \item the mapped analyte field
#'   \item the mapped result field
#'   \item the mapped reporting flag field
#'   \item `analysis_unit()` for axis labeling
#'   \item `analyte_label()` and `short_analyte_label()` for titles
#' }
#'
#' This allows boxplots to be generated consistently regardless of
#' the original source column names used by the underlying dataset.
#'
#' @return
#' A named list of plot objects. One boxplot is produced for each
#' analyte in the mapped analyte column.
#'
#'
#' @export
boxplot.env_schema <- function(
  df,
  coef = 1.5,
  scale_y_trans = "identity",
  show_points = FALSE,
  fill = NULL,
  notch = FALSE,
  plot_ci = FALSE,
  standards = FALSE,
  point_size = 2,
  short_name = FALSE,
  coord_flip = FALSE,
  legend_title = NULL,
  add_explanation = FALSE,
  ...
) {
  validate_env_schema(df)

  if (nrow(df) == 0) {
    rlang::abort(
      "No observations available to plot."
    )
  }

  .validate_boxplot_args(
    df = df,
    fill = fill,
    scale_y_trans = scale_y_trans,
    coef = coef,
    notch = notch,
    show_points = show_points,
    short_name = short_name,
    coord_flip = coord_flip,
    plot_ci = plot_ci,
    standards = standards,
    legend_title = legend_title,
    add_explanation = add_explanation
  )

  explanation <- NULL

  if (isTRUE(add_explanation)) {
    explanation <- .ggplot_box_legend()
  }

  location <- location_var(df)
  analyte <- analyte_var(df)
  result <- analysis_result_var(df)

  split(df, as.character(df[[analyte]])) |>
    purrr::imap(
      ~ .boxplot_build(
        df = .x,
        location = location,
        analyte = analyte,
        result = result,
        coef = coef,
        scale_y_trans = scale_y_trans,
        show_points = show_points,
        fill = fill,
        notch = notch,
        plot_ci = plot_ci,
        standards = standards,
        point_size = point_size,
        short_name = short_name,
        coord_flip = coord_flip,
        legend_title = legend_title,
        add_explanation = add_explanation,
        explanation = explanation
      )
    )
}

#' Prepare Boxplot Plotting Data
#'
#' Creates the derived `non_detect` variable using
#' standardized censoring information.
#'
#' Detection status is determined from `.censored`
#' rather than laboratory reporting flags.
#'
#' @param df An env_schema subset.
#'
#' @return A data frame with a `non_detect` factor column.
#'
#' @noRd
.prepare_boxplot_data <- function(df) {
  .validate_required_cols(
    df,
    ".censored"
  )

  df |>
    dplyr::mutate(
      non_detect = factor(
        dplyr::if_else(
          .censored %in% TRUE,
          "Non-detect",
          "Detected"
        ),
        levels = c(
          "Detected",
          "Non-detect"
        )
      )
    )
}

#' Helper function to plot boxplots for groundwater data
#'
#' @noRd

.create_boxplot_base <- function(
  df,
  x,
  y,
  fill,
  scale_y_trans,
  unit_lbl,
  title,
  legend_title
) {
  if (!is.null(fill)) {
    mapping <- ggplot2::aes(
      x = .data[[x]],
      y = .data[[y]],
      fill = .data[[fill]]
    )
  } else {
    mapping <- ggplot2::aes(
      x = .data[[x]],
      y = .data[[y]]
    )
  }

  y_label <- "Analysis Result"

  if (!identical(unit_lbl, "")) {
    y_label <- paste0(
      y_label,
      " (",
      unit_lbl,
      ")"
    )
  }

  if (scale_y_trans != "identity") {
    y_label <- paste0(
      y_label,
      "\nScale: ",
      scale_y_trans
    )
  }

  ggplot2::ggplot(df, mapping) +
    .theme_manager() +
    EnvStats::stat_n_text(vjust = 1.5) +
    ggplot2::labs(
      title = title,
      x = "Location ID",
      y = y_label,
      fill = legend_title
    ) +
    ggplot2::scale_y_continuous(
      trans = scale_y_trans,
      breaks = scales::pretty_breaks(),
      labels = prettyNum,
      sec.axis = ggplot2::dup_axis(name = NULL)
    ) +
    ggplot2::guides(
      shape = ggplot2::guide_legend("Detection"),
      color = ggplot2::guide_legend(
        title = "Standard"
      ),
      linetype = ggplot2::guide_legend(
        title = "Standard"
      )
    )
}

#' Helper function to plot boxplots for groundwater data
#'
#' @noRd

.add_boxplot_layers <- function(
  plot,
  coef,
  notch,
  plot_ci,
  point_size
) {
  if (isTRUE(plot_ci)) {
    boot_ci <- function(x) {
      ci <- Hmisc::smean.cl.boot(x)

      data.frame(
        y = ci[1],
        ymin = ci[2],
        ymax = ci[3]
      )
    }

    plot +
      ggplot2::geom_boxplot(
        coef = coef,
        notch = notch,
        outlier.size = point_size
      ) +
      ggplot2::stat_summary(
        fun.data = boot_ci,
        geom = "errorbar",
        colour = "red",
        width = 0.25
      ) +
      ggplot2::stat_summary(
        fun = mean,
        geom = "point",
        colour = "red",
        size = point_size
      )
  } else {
    plot +
      ggplot2::geom_boxplot(
        coef = coef,
        notch = notch,
        outlier.size = point_size
      )
  }
}

#' Helper function to plot boxplots for groundwater data
#'
#' @noRd

.add_points <- function(
  plot,
  show_points,
  point_size
) {
  if (!isTRUE(show_points)) {
    return(plot)
  }

  if (!"non_detect" %in% names(plot$data)) {
    return(plot)
  }

  if (!any(!is.na(plot$data$non_detect))) {
    return(plot)
  }

  plot <- plot +
    ggplot2::scale_shape_manual(
      values = c(
        "Detected" = 16,
        "Non-detect" = 1
      ),
      drop = FALSE
    ) +
    ggplot2::guides(
      shape = ggplot2::guide_legend("Detection")
    )

  if (requireNamespace("ggbeeswarm", quietly = TRUE)) {
    plot <- plot +
      ggbeeswarm::geom_beeswarm(
        ggplot2::aes(shape = non_detect),
        size = point_size,
        orientation = "x"
      )
  } else {
    plot <- plot +
      ggplot2::geom_jitter(
        ggplot2::aes(shape = non_detect),
        width = 0.20,
        size = point_size
      )
  }

  plot
}

#' Construct boxplot title
#'
#' Uses `short_analyte_label` when available and falls back to `analyte_label`
#' column when metadata are unavailable.
#'
#' @noRd
.get_plot_title <- function(
  df,
  analyte,
  short_name = FALSE
) {
  fallback <- dplyr::first(
    df[[analyte]]
  )

  labels <- if (short_name) {
    short_analyte_label(df)
  } else {
    analyte_label(df)
  }

  labels <- stats::na.omit(labels)

  name <- dplyr::first(
    labels,
    default = fallback
  )

  paste("Boxplot for", name)
}
#' Extract analysis unit label
#'
#' Returns the first non-missing analytical unit associated with the
#' dataset.
#'
#' @noRd
.get_unit_label <- function(df) {
  units <- stats::na.omit(
    analysis_unit(df)
  )

  if (length(units) > 0) {
    return(units[[1]])
  }

  ""
}

#' Helper function to plot boxplots for groundwater data
#'
#' @noRd

.theme_manager <- function(base_family = "sans", ...) {
  ggplot2::theme_bw(base_family = base_family, ...) +
    ggplot2::theme(
      legend.background = ggplot2::element_rect(),
      panel.grid = ggplot2::element_blank(),
      axis.ticks.length = ggplot2::unit(-0.05, "in"),
      plot.margin = ggplot2::margin(
        t = 1,
        r = 1,
        b = 1,
        l = 1,
        unit = "lines"
      ),
      axis.title.x = ggplot2::element_text(
        vjust = -1.5,
        size = 12
      ),
      axis.text.x = ggplot2::element_text(
        angle = 90,
        size = 10,
        margin = ggplot2::margin(
          t = 0.3,
          r = 0.3,
          b = 0.3,
          l = 0.3,
          unit = "cm"
        )
      ),
      axis.ticks.x = ggplot2::element_blank(),
      axis.title.y = ggplot2::element_text(vjust = 0.5, size = 12),
      axis.title.y.right = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(
        margin = ggplot2::margin(
          t = 0.3,
          r = 0.3,
          b = 0.3,
          l = 0.3,
          unit = "cm"
        )
      ),
      plot.title = ggplot2::element_text(
        hjust = 0.5,
        size = 16
      )
    )
}

#' Helper function to plot boxplots for groundwater data
#'
#' @noRd

.ggplot_box_legend <- function(family = "sans") {
  # Create data to use in the boxplot legend:
  set.seed(100)

  sample_df <- data.frame(parameter = "test", values = sample(500))

  # Extend the top whisker a bit:
  sample_df$values[1:100] <- 701:800
  # Make sure there's only 1 lower outlier:
  sample_df$values[1] <- -350

  # Function to calculate important values:
  ggplot2_boxplot <- function(x) {
    quartiles <- as.numeric(quantile(x, probs = c(0.25, 0.5, 0.75)))

    names(quartiles) <- c(
      "25th percentile",
      "50th percentile\n(median)",
      "75th percentile"
    )

    IQR <- diff(quartiles[c(1, 3)])

    upper_whisker <- max(x[x < (quartiles[3] + 1.5 * IQR)])
    lower_whisker <- min(x[x > (quartiles[1] - 1.5 * IQR)])

    upper_dots <- x[x > (quartiles[3] + 1.5 * IQR)]
    lower_dots <- x[x < (quartiles[1] - 1.5 * IQR)]

    return(list(
      "quartiles" = quartiles,
      "25th percentile" = as.numeric(quartiles[1]),
      "50th percentile\n(median)" = as.numeric(quartiles[2]),
      "75th percentile" = as.numeric(quartiles[3]),
      "IQR" = IQR,
      "upper_whisker" = upper_whisker,
      "lower_whisker" = lower_whisker,
      "upper_dots" = upper_dots,
      "lower_dots" = lower_dots
    ))
  }

  # Get those values:
  ggplot_output <- ggplot2_boxplot(sample_df$values)

  # Create the legend:
  # The main elements of the plot (the boxplot, error bars, and count)
  # are the easy part.
  # The text describing each of those takes a lot of fiddling to
  # get the location and style just right:
  explain_plot <- ggplot2::ggplot() +
    ggplot2::stat_boxplot(
      data = sample_df,
      ggplot2::aes(x = parameter, y = values),
      geom = 'errorbar',
      width = 0.3
    ) +
    ggplot2::geom_boxplot(
      data = sample_df,
      ggplot2::aes(x = parameter, y = values),
      width = 0.3,
      fill = "lightgrey"
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = 1, y = 950, label = "500"),
      hjust = 0.5
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = 1.17, y = 950, label = "Number of values"),
      fontface = "bold",
      vjust = 0.4
    ) +
    ggplot2::theme_minimal(base_size = 5, base_family = family) +
    ggplot2::geom_segment(ggplot2::aes(
      x = 2.3,
      xend = 2.3,
      y = ggplot_output[["25th percentile"]],
      yend = ggplot_output[["75th percentile"]]
    )) +
    ggplot2::geom_segment(ggplot2::aes(
      x = 1.2,
      xend = 2.3,
      y = ggplot_output[["25th percentile"]],
      yend = ggplot_output[["25th percentile"]]
    )) +
    ggplot2::geom_segment(ggplot2::aes(
      x = 1.2,
      xend = 2.3,
      y = ggplot_output[["75th percentile"]],
      yend = ggplot_output[["75th percentile"]]
    )) +
    ggplot2::geom_text(
      ggplot2::aes(x = 2.4, y = ggplot_output[["50th percentile\n(median)"]]),
      label = "Interquartile\nrange",
      fontface = "bold",
      vjust = 0.4
    ) +
    ggplot2::geom_text(
      ggplot2::aes(
        x = c(1.17, 1.17),
        y = c(
          ggplot_output[["upper_whisker"]],
          ggplot_output[["lower_whisker"]]
        ),
        label = c(
          "Largest value within 1.5 times\ninterquartile range above\n75th percentile",
          "Smallest value within 1.5 times\ninterquartile range below\n25th percentile"
        )
      ),
      fontface = "bold",
      vjust = 0.9
    ) +
    ggplot2::geom_text(
      ggplot2::aes(
        x = c(1.17),
        y = ggplot_output[["lower_dots"]],
        label = "Outside value"
      ),
      vjust = 0.5,
      fontface = "bold"
    ) +
    ggplot2::geom_text(
      ggplot2::aes(
        x = c(1.9),
        y = ggplot_output[["lower_dots"]],
        label = "-Value is >1.5 times and"
      ),
      vjust = 0.5
    ) +
    ggplot2::geom_text(
      ggplot2::aes(
        x = 1.17,
        y = ggplot_output[["lower_dots"]],
        label = "<3 times the interquartile range\nbeyond either end of the box"
      ),
      vjust = 1.5
    ) +
    ggplot2::geom_label(
      ggplot2::aes(
        x = 1.17,
        y = ggplot_output[["quartiles"]],
        label = names(ggplot_output[["quartiles"]])
      ),
      vjust = c(0.4, 0.85, 0.4),
      fill = "white",
      linewidth = 0
    ) +
    ggplot2::ylab("") +
    ggplot2::xlab("") +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      aspect.ratio = 4 / 3,
      plot.title = ggplot2::element_text(hjust = 0.5, size = 10),
      plot.margin = ggplot2::margin(
        t = 1,
        r = 0,
        b = 0,
        l = 0,
        unit = "cm"
      )
    ) +
    ggplot2::coord_cartesian(xlim = c(1.4, 3.1), ylim = c(-600, 900)) +
    ggplot2::labs(title = "EXPLANATION")

  return(explain_plot)
}

#' Validate boxplot arguments
#'
#' @noRd
.validate_boxplot_args <- function(
  df,
  fill,
  scale_y_trans,
  coef,
  notch,
  show_points,
  short_name,
  coord_flip,
  plot_ci,
  standards,
  legend_title,
  add_explanation
) {
  .check_flag(notch, "notch")
  .check_flag(show_points, "show_points")
  .check_flag(short_name, "short_name")
  .check_flag(coord_flip, "coord_flip")
  .check_flag(plot_ci, "plot_ci")
  .check_flag(standards, "standards")
  .check_flag(add_explanation, "add_explanation")

  if (
    !is.null(fill) &&
      (!is.character(fill) || length(fill) != 1)
  ) {
    stop(
      "fill must be NULL or a single column name.",
      call. = FALSE
    )
  }

  if (
    !is.null(fill) &&
      !fill %in% names(df)
  ) {
    stop(
      "Column '",
      fill,
      "' not found.",
      call. = FALSE
    )
  }

  if (
    !is.null(legend_title) &&
      (!is.character(legend_title) ||
        length(legend_title) != 1)
  ) {
    stop(
      "legend_title must be NULL or a single character string.",
      call. = FALSE
    )
  }

  tryCatch(
    scales::as.trans(scale_y_trans),
    error = function(e) {
      stop(
        "Invalid scale_y_trans value.",
        call. = FALSE
      )
    }
  )

  result_col <- analysis_result_var(df)

  if (!result_col %in% names(df)) {
    stop(
      "Mapped result column not found.",
      call. = FALSE
    )
  }

  if (!is.numeric(df[[result_col]])) {
    stop(
      result_col,
      " must be numeric.",
      call. = FALSE
    )
  }

  if (
    scale_y_trans %in%
      c("log", "log10", "log2") &&
      any(df[[result_col]] <= 0, na.rm = TRUE)
  ) {
    stop(
      "Log transformations require all values to be positive.",
      call. = FALSE
    )
  }

  if (
    identical(scale_y_trans, "sqrt") &&
      any(df[[result_col]] < 0, na.rm = TRUE)
  ) {
    stop(
      "Sqrt transformation requires non-negative values.",
      call. = FALSE
    )
  }

  if (
    !is.numeric(coef) ||
      length(coef) != 1 ||
      is.na(coef) ||
      coef <= 0
  ) {
    stop(
      "coef must be a single positive number.",
      call. = FALSE
    )
  }

  if (
    isTRUE(short_name) &&
      all(is.na(short_analyte_label(df)))
  ) {
    rlang::warn(
      "short analyte labels not found."
    )
  }

  invisible(TRUE)
}

#' Create a correlation plot
#'
#' `corr_plot()` is an S3 generic that supports both raw data frames
#' and `env_schema` objects.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return A `GGally::ggpairs` correlation plot.
#'
#' @export
corr_plot <- function(df, ...) {
  UseMethod("corr_plot")
}

#' @rdname corr_plot
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @details
#' For data frames, `corr_plot()` converts the supplied data to an
#' `env_schema` object using the specified column mappings, then
#' dispatches to [corr_plot.env_schema()].
#'
#' @export
corr_plot.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  corr_plot(df, ...)
}

#' @rdname corr_plot
#'
#' @param constituents Character vector of analytes to include. Defaults to
#'   all analytes in the data.
#' @param sample_locations Character vector of locations to include. Defaults
#'   to all locations in the data.
#'
#' @export
corr_plot.env_schema <- function(
  df,
  constituents = NULL,
  sample_locations = NULL,
  ...
) {
  validate_env_schema(df)

  if (!requireNamespace("GGally", quietly = TRUE)) {
    cli::cli_abort(
      "{.pkg GGally} is required to create correlation plots."
    )
  }

  location_col <- location_var(df)
  sample_date_col <- sample_date_var(df)
  analyte_col <- analyte_var(df)
  result_col <- analysis_result_var(df)

  corr_data <- .get_corr_data(
    df = df,
    constituents = constituents,
    sample_locations = sample_locations
  )

  correlation_columns <- setdiff(
    names(corr_data),
    c(location_col, sample_date_col)
  )

  if (length(correlation_columns) < 2) {
    cli::cli_abort(
      "At least two analytes are required to create a correlation plot."
    )
  }

  plot <- GGally::ggpairs(
    data = corr_data,
    columns = correlation_columns,
    mapping = ggplot2::aes(
      colour = !!rlang::sym(location_col)
    )
  ) +
    .scale_color_env(
      name = location_col
    )

  plot
}

#' Prepare correlation data from an env_schema object
#'
#' @noRd
.get_corr_data <- function(
  df,
  constituents = NULL,
  sample_locations = NULL
) {
  location_col <- location_var(df)
  sample_date_col <- sample_date_var(df)
  analyte_col <- analyte_var(df)
  result_col <- analysis_result_var(df)

  if (is.null(constituents)) {
    constituents <- df |>
      dplyr::pull(.data[[analyte_col]]) |>
      unique() |>
      stats::na.omit()
  }

  if (is.null(sample_locations)) {
    sample_locations <- df |>
      dplyr::pull(.data[[location_col]]) |>
      unique() |>
      stats::na.omit()
  }

  if (length(constituents) == 0) {
    cli::cli_abort("No constituents were supplied or found in the data.")
  }

  if (length(sample_locations) == 0) {
    cli::cli_abort("No sample locations were supplied or found in the data.")
  }

  df |>
    dplyr::filter(
      .data[[analyte_col]] %in% constituents,
      .data[[location_col]] %in% sample_locations
    ) |>
    dplyr::group_by(
      .data[[location_col]],
      .data[[sample_date_col]],
      .data[[analyte_col]]
    ) |>
    dplyr::summarise(
      .analysis_result = if (all(is.na(.data[[result_col]]))) {
        NA_real_
      } else {
        mean(.data[[result_col]], na.rm = TRUE)
      },
      .groups = "drop"
    ) |>
    tidyr::pivot_wider(
      id_cols = dplyr::all_of(
        c(location_col, sample_date_col)
      ),
      names_from = dplyr::all_of(analyte_col),
      values_from = .analysis_result
    )
}

#' Piper Diagram
#'
#' Creates a Piper diagram for hydrochemical facies interpretation
#' using major-ion chemistry data.
#'
#' `piper_plot()` is an S3 generic that supports both raw data frames
#' and `env_schema` objects.
#'
#' For data frames, environmental column mappings must be supplied.
#' For `env_schema` objects, mapped schema fields are used automatically.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A ggplot object containing a Piper diagram.
#'
#' @export
piper_plot <- function(df, ...) {
  UseMethod("piper_plot")
}

#' @rdname piper_plot
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @details
#' For data frames, `piper_plot()` first converts the supplied data
#' to an `env_schema` object using the specified column mappings and
#' then dispatches to [piper_plot.env_schema()].
#'
#' @export
piper_plot.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  piper_plot(df, ...)
}


#' @rdname piper_plot
#'
#' @param x_cation Character vector identifying analytes representing calcium.
#' @param y_cation Character vector identifying analytes representing magnesium.
#' @param z_cation Character vector identifying analytes representing sodium and potassium.
#' @param x_anion Character vector identifying analytes representing chloride.
#' @param y_anion Character vector identifying analytes representing bicarbonate.
#' @param z_anion Character vector identifying analytes representing sulfate.
#' @param x_cation_label Label for the calcium axis.
#' @param y_cation_label Label for the magnesium axis.
#' @param z_cation_label Label for the sodium plus potassium axis.
#' @param x_anion_label Label for the chloride axis.
#' @param y_anion_label Label for the bicarbonate/carbonate axis.
#' @param z_anion_label Label for the sulfate axis.
#' @param x_z_anion_label Label displayed on the upper-left side of the
#'   Piper diamond.
#' @param x_y_cation_label Label displayed on the upper-right side of
#'   the Piper diamond.
#' @param facies_labels Controls hydrochemical facies
#'   annotations in the Piper diamond.
#'
#'   One of:
#'
#'   \describe{
#'     \item{none}{No facies labels.}
#'     \item{unique}{One label per distinct water type.}
#'     \item{all}{One label per classified sample.}
#'   }
#'
#' @param facies_threshold Minimum percentage required
#'   to classify a dominant ionic component.
#' @param facies_label_size Text size for facies labels.
#' @param scale_analyte Optional canonical analyte identifier
#'   used to scale point size according to standardized
#'   analytical concentrations.
#' @param grid_interval Numeric percentage interval used to generate
#'   Piper gridlines. Default is 20.
#' @param color_col Optional column used to map point color.
#'   Defaults to the mapped location column. Supports
#'   categorical and numeric variables.
#' @param shape_col Optional column used to map point shape.
#'   Values are treated as categorical.
#' @param alpha Point transparency between 0 and 1.
#' @param point_size Minimum point size when analyte scaling
#'   is enabled, or constant point size otherwise.
#' @param max_point_size Maximum point size when
#'   scale_analyte is supplied.
#' @param label_size Axis label size.
#' @param title Optional plot title.
#'
#' @details
#' Piper diagrams display normalized major-ion chemistry within
#' cation and anion ternary plots and a central hydrochemical
#' facies diamond.
#'
#' Major ions are converted to milliequivalents per liter (meq/L),
#' normalized to ionic percentages, and transformed into Piper
#' coordinates before plotting.
#'
#' For `env_schema` objects, analyte, result, unit, sample_date, and
#' location fields are obtained directly from schema mappings.
#' Color and shape mappings are resolved at the
#' location/sample-date level.
#'
#' When scale_analyte is supplied, concentrations are
#' obtained using the canonical analyte identifier and
#' standardized analytical results.
#'
#' Point-size scaling is applied consistently to the
#' cation triangle, anion triangle, and central diamond.
#'
#' Missing scaling-analyte concentrations use point_size.
#'
#' @section Validation:
#'
#' Input data are validated for:
#'
#' \itemize{
#'   \item required major ions;
#'   \item supported analytical units;
#'   \item duplicate analyte measurements;
#'   \item completeness of major-ion chemistry.
#' }
#'
#' @examples
#' data(gw)
#'
#' piper_plot(gw)
#'
#' piper_plot(
#'   gw,
#'   scale_analyte = "tds"
#' )
#'
#' piper_plot(
#'   gw,
#'   x_cation_label = "Ca^{\"2+\"}"
#' )
#'
#' @export
piper_plot.env_schema <- function(
  df,
  x_cation = "calcium",
  x_cation_label = "Ca^{\"2+\"}",
  y_cation = "magnesium",
  y_cation_label = "Mg^{\"2+\"}",
  z_cation = c(
    "sodium",
    "potassium"
  ),
  z_cation_label = "Na^{\"+\"} + K^{\"+\"}",
  x_anion = "chloride",
  x_anion_label = "Cl^{\"-\"}",
  y_anion = "bicarbonate",
  y_anion_label = "HCO[3]^{\"-\"}",
  z_anion = "sulfate",
  z_anion_label = "SO[4]^{\"2-\"}",
  x_z_anion_label = "SO[4]^{\"2-\"} + Cl^{\"-\"}",
  x_y_cation_label = "Ca^{\"2+\"} + Mg^{\"2+\"}",
  facies_labels = c("none", "unique", "all"),
  facies_threshold = 50,
  facies_label_size = 2.5,
  grid_interval = 20,
  percentage_label_size = 2.5,
  scale_analyte = NULL,
  color_col = NULL,
  shape_col = NULL,
  alpha = 0.7,
  point_size = 3,
  max_point_size = 8,
  label_size = 3,
  title = NULL,
  ...
) {
  validate_env_schema(df)

  piper_df <- .prepare_piper_plot_data(
    df = df,
    x_cation = x_cation,
    y_cation = y_cation,
    z_cation = z_cation,
    x_anion = x_anion,
    y_anion = y_anion,
    z_anion = z_anion,
    scale_analyte = scale_analyte,
    color_col = color_col,
    shape_col = shape_col
  )

  .build_piper_base(
    piper_df = piper_df,
    location_col = location_var(df),
    color_col = color_col,
    shape_col = shape_col,
    scale_analyte = scale_analyte,
    grid_interval = grid_interval,
    facies_labels = facies_labels,
    facies_threshold = facies_threshold,
    facies_label_size = facies_label_size,
    alpha = alpha,
    point_size = point_size,
    max_point_size = max_point_size,
    percentage_label_size = percentage_label_size,
    label_size = label_size,
    x_cation_label = x_cation_label,
    y_cation_label = y_cation_label,
    z_cation_label = z_cation_label,
    x_anion_label = x_anion_label,
    y_anion_label = y_anion_label,
    z_anion_label = z_anion_label,
    x_z_anion_label = x_z_anion_label,
    x_y_cation_label = x_y_cation_label,
    title = title
  )
}

#' Prepare Piper Plot Data
#'
#' Calculates Piper coordinates and attaches optional
#' sample-level aesthetic metadata.
#'
#' @noRd
.prepare_piper_plot_data <- function(
  df,
  x_cation,
  y_cation,
  z_cation,
  x_anion,
  y_anion,
  z_anion,
  scale_analyte = NULL,
  color_col = NULL,
  shape_col = NULL
) {
  validate_env_schema(df)

  location_col <- location_var(df)
  date_col <- sample_date_var(df)

  keys <- c(
    location_col,
    date_col
  )

  # --------------------------------------------------
  # Validate aesthetic column arguments
  # --------------------------------------------------

  for (arg_name in c(
    "color_col",
    "shape_col"
  )) {
    value <- get(arg_name)

    if (is.null(value)) {
      next
    }

    if (
      !is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !nzchar(value) ||
        !value %in% names(df)
    ) {
      rlang::abort(
        paste0(
          "`",
          arg_name,
          "` must identify one column in `df`."
        )
      )
    }
  }

  if (!is.null(scale_analyte)) {
    if (
      !is.character(scale_analyte) ||
        length(scale_analyte) != 1L ||
        is.na(scale_analyte) ||
        !nzchar(scale_analyte)
    ) {
      rlang::abort(
        "`scale_analyte` must be a single canonical analyte identifier."
      )
    }
  }

  # --------------------------------------------------
  # Calculate Piper coordinates
  # --------------------------------------------------

  piper_df <- piper_data(
    df,
    x_cation = x_cation,
    y_cation = y_cation,
    z_cation = z_cation,
    x_anion = x_anion,
    y_anion = y_anion,
    z_anion = z_anion,
    scale_analyte = scale_analyte
  )

  # --------------------------------------------------
  # Prepare aesthetic metadata
  # --------------------------------------------------

  aesthetic_cols <- unique(
    setdiff(
      c(
        color_col,
        shape_col
      ),
      keys
    )
  )

  metadata <- .prepare_piper_aesthetics(
    df = df,
    columns = aesthetic_cols
  )

  join_cols <- setdiff(
    names(metadata),
    keys
  )

  # Avoid joining columns already present.
  join_cols <- setdiff(
    join_cols,
    names(piper_df)
  )

  if (length(join_cols) > 0L) {
    metadata <- metadata |>
      dplyr::select(
        dplyr::all_of(
          c(keys, join_cols)
        )
      )

    piper_df <- piper_df |>
      dplyr::left_join(
        metadata,
        by = keys,
        relationship = "many-to-one"
      )
  }

  # --------------------------------------------------
  # Validate analyte-based size scaling
  # --------------------------------------------------

  if (!is.null(scale_analyte)) {
    if (!scale_analyte %in% names(piper_df)) {
      cli::cli_warn(
        "Size scaling analyte not available; using constant point size."
      )

      piper_df[[scale_analyte]] <- NA_real_
    }

    values <- piper_df[[scale_analyte]]

    if (!is.numeric(values)) {
      rlang::abort(
        "`scale_analyte` must resolve to numeric concentrations."
      )
    }

    invalid <- !is.na(values) &
      (!is.finite(values) |
        values < 0)

    if (any(invalid)) {
      rlang::abort(
        "`scale_analyte` must contain finite, non-negative concentrations."
      )
    }
  }

  piper_df
}

#' Prepare Piper Point Sizes
#'
#' Creates a plotting-specific size variable from a
#' selected analyte concentration.
#'
#' Missing concentrations receive the minimum observed
#' concentration for plotting purposes.
#'
#' @param df Piper coordinate data.
#' @param scale_analyte Canonical analyte identifier.
#'
#' @return A data frame with `.piper_size_value`.
#'
#' @noRd
.prepare_piper_point_sizes <- function(
  df,
  scale_analyte = NULL
) {
  if (is.null(scale_analyte)) {
    return(df)
  }

  values <- df[[scale_analyte]]

  valid <- is.finite(values) &
    values >= 0

  df$.piper_size_missing <- !valid

  if (!any(valid)) {
    df$.piper_size_value <- rep(
      0,
      nrow(df)
    )

    return(df)
  }

  minimum <- min(
    values[valid]
  )

  df$.piper_size_value <- values

  df$.piper_size_value[
    !valid
  ] <- minimum

  df
}

#' Prepare Piper Aesthetic Metadata
#'
#' Extracts and validates sample-level aesthetic metadata.
#'
#' Each requested aesthetic must have one unambiguous
#' value per location and sample date.
#'
#' @param df An env_schema object.
#' @param columns Character vector of aesthetic columns.
#'
#' @return A tibble containing sample-level metadata.
#'
#' @noRd
.prepare_piper_aesthetics <- function(
  df,
  columns = character()
) {
  location_col <- location_var(df)
  date_col <- sample_date_var(df)

  keys <- c(
    location_col,
    date_col
  )

  columns <- unique(
    setdiff(columns, keys)
  )

  missing_cols <- setdiff(
    columns,
    names(df)
  )

  if (length(missing_cols) > 0L) {
    rlang::abort(
      paste(
        "Unknown Piper aesthetic columns:",
        paste(missing_cols, collapse = ", ")
      )
    )
  }

  metadata <- df |>
    dplyr::select(
      dplyr::all_of(
        c(keys, columns)
      )
    ) |>
    dplyr::distinct()

  if (length(columns) == 0L) {
    return(metadata)
  }

  # Validate each aesthetic independently.
  # This identifies conflicting values within samples.
  for (column in columns) {
    conflicts <- metadata |>
      dplyr::group_by(
        dplyr::across(
          dplyr::all_of(keys)
        )
      ) |>
      dplyr::summarise(
        n_values = dplyr::n_distinct(
          .data[[column]],
          na.rm = FALSE
        ),
        .groups = "drop"
      ) |>
      dplyr::filter(
        n_values > 1L
      )

    if (nrow(conflicts) > 0L) {
      rlang::abort(
        paste0(
          "Piper aesthetic column `",
          column,
          "` contains conflicting values for ",
          nrow(conflicts),
          " sample(s)."
        )
      )
    }
  }

  metadata
}

#' Build Piper Diagram
#'
#' Constructs a complete Piper diagram from prepared
#' plotting coordinates.
#'
#' This helper is shared by static and animated Piper
#' plotting functions.
#'
#' @noRd
.build_piper_base <- function(
  piper_df,
  location_col,
  color_col = NULL,
  shape_col = NULL,
  scale_analyte = NULL,
  facies_labels = c("none", "unique", "all"),
  facies_threshold = 50,
  facies_label_size = 2.5,
  grid_interval = 20,
  alpha = 0.7,
  point_size = 3,
  max_point_size = 8,
  label_size = 3,
  percentage_label_size = 2.5,
  x_cation_label = "Ca^{\"2+\"}",
  y_cation_label = "Mg^{\"2+\"}",
  z_cation_label = "Na^{\"+\"} + K^{\"+\"}",
  x_anion_label = "Cl^{\"-\"}",
  y_anion_label = "HCO[3]^{\"-\"}",
  z_anion_label = "SO[4]^{\"2-\"}",
  x_z_anion_label = "SO[4]^{\"2-\"} + Cl^{\"-\"}",
  x_y_cation_label = "Ca^{\"2+\"} + Mg^{\"2+\"}",
  title = NULL
) {
  required_cols <- c(
    location_col,
    "cation_x",
    "cation_y",
    "anion_x",
    "anion_y",
    "diamond_x",
    "diamond_y"
  )

  .validate_required_cols(
    piper_df,
    required_cols
  )

  facies_labels <- match.arg(
    facies_labels
  )

  if (is.null(color_col)) {
    color_col <- location_col
  }

  for (arg in c(
    "point_size",
    "max_point_size"
  )) {
    value <- get(arg)

    if (
      !is.numeric(value) ||
        length(value) != 1L ||
        !is.finite(value) ||
        value <= 0
    ) {
      rlang::abort(
        paste0(
          "`",
          arg,
          "` must be a finite positive number."
        )
      )
    }
  }

  if (
    !is.numeric(alpha) ||
      length(alpha) != 1L ||
      !is.finite(alpha) ||
      alpha < 0 ||
      alpha > 1
  ) {
    rlang::abort(
      "`alpha` must be between 0 and 1."
    )
  }

  if (!color_col %in% names(piper_df)) {
    rlang::abort(
      "`color_col` is not available in Piper plotting data."
    )
  }

  if (
    !is.null(shape_col) &&
      !shape_col %in% names(piper_df)
  ) {
    rlang::abort(
      "`shape_col` is not available in Piper plotting data."
    )
  }

  piper_df <- .prepare_piper_point_sizes(
    df = piper_df,
    scale_analyte = scale_analyte
  )

  scale_col <- if (is.null(scale_analyte)) {
    NULL
  } else {
    ".piper_size_value"
  }

  cation_df <- piper_df |>
    dplyr::filter(
      is.finite(cation_x),
      is.finite(cation_y)
    )

  anion_df <- piper_df |>
    dplyr::filter(
      is.finite(anion_x),
      is.finite(anion_y)
    )

  diamond_df <- piper_df |>
    dplyr::filter(
      is.finite(diamond_x),
      is.finite(diamond_y)
    )

  p <- .ggplot_piper(
    grid_interval = grid_interval,
    percentage_label_size = percentage_label_size
  )

  # Cation triangle
  p <- .add_piper_points(
    plot = p,
    data = cation_df,
    x = "cation_x",
    y = "cation_y",
    location_col = location_col,
    color_col = color_col,
    shape_col = shape_col,
    scale_col = scale_col,
    alpha = alpha,
    point_size = point_size
  )

  # Anion triangle
  p <- .add_piper_points(
    plot = p,
    data = anion_df,
    x = "anion_x",
    y = "anion_y",
    location_col = location_col,
    color_col = color_col,
    shape_col = shape_col,
    scale_col = scale_col,
    alpha = alpha,
    point_size = point_size
  )

  # Central diamond
  p <- .add_piper_points(
    plot = p,
    data = diamond_df,
    x = "diamond_x",
    y = "diamond_y",
    location_col = location_col,
    color_col = color_col,
    shape_col = shape_col,
    scale_col = scale_col,
    alpha = alpha,
    point_size = point_size
  )

  # Chemical labels
  p <- .add_piper_labels(
    plot = p,
    label_size = label_size,
    x_cation_label = x_cation_label,
    y_cation_label = y_cation_label,
    z_cation_label = z_cation_label,
    x_anion_label = x_anion_label,
    y_anion_label = y_anion_label,
    z_anion_label = z_anion_label,
    x_z_anion_label = x_z_anion_label,
    x_y_cation_label = x_y_cation_label
  )

  if (facies_labels != "none") {
    p <- .add_piper_facies(
      plot = p,
      piper_df = piper_df,
      facies_labels = facies_labels,
      threshold = facies_threshold,
      label_size = facies_label_size
    )
  }

  if (!is.null(scale_analyte)) {
    p <- p +
      ggplot2::scale_size_continuous(
        name = .piper_scale_label(
          scale_analyte
        ),
        range = c(
          point_size,
          max_point_size
        )
      )
  }

  color_values <- piper_df[[color_col]]

  if (
    is.numeric(color_values) &&
      !is.factor(color_values)
  ) {
    p <- p +
      ggplot2::scale_colour_viridis_c(
        name = color_col,
        na.value = "grey70"
      )
  } else {
    p <- p +
      .scale_color_env(
        name = color_col
      )
  }

  guide_args <- list(
    colour = ggplot2::guide_legend(
      title = location_col
    ),
    alpha = "none"
  )

  if (!is.null(shape_col)) {
    p <- p +
      .scale_piper_shape(
        values = piper_df[[shape_col]],
        name = shape_col
      )
  }

  p <- p +
    ggplot2::guides(
      colour = ggplot2::guide_legend(
        order = 1
      ),
      shape = ggplot2::guide_legend(
        order = 2
      ),
      size = ggplot2::guide_legend(
        order = 3
      )
    )

  p +
    do.call(
      ggplot2::guides,
      guide_args
    ) +
    ggplot2::labs(
      title = title
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        hjust = 0.5
      )
    )
}

#' Add Piper Facies Labels
#'
#' Annotates the central Piper diamond with hydrochemical
#' water-type classifications.
#'
#' @param plot A ggplot object.
#' @param piper_df Prepared Piper coordinate data.
#' @param facies_labels Labeling mode.
#' @param threshold Dominance threshold.
#' @param label_size Text size.
#' @param location_col Mapped location column.
#' @param sample_date_col Mapped sample-date column.
#'
#' @return A ggplot object.
#'
#' @noRd
.add_piper_facies <- function(
  plot,
  piper_df,
  facies_labels = c("none", "unique", "all"),
  threshold = 50,
  label_size = 2.5,
  location_col = NULL,
  sample_date_col = NULL
) {
  facies_labels <- match.arg(facies_labels)

  if (facies_labels == "none") {
    return(plot)
  }

  facies <- .transform_piper_facies(
    piper_df = piper_df,
    threshold = threshold
  ) |>
    dplyr::filter(
      is.finite(diamond_x),
      is.finite(diamond_y),
      !is.na(water_type)
    )

  if (nrow(facies) == 0L) {
    return(plot)
  }

  if (facies_labels == "unique") {
    # One representative label per water type.
    label_df <- facies |>
      dplyr::group_by(water_type) |>
      dplyr::summarise(
        diamond_x = stats::median(diamond_x),
        diamond_y = stats::median(diamond_y),
        n_samples = dplyr::n(),
        .groups = "drop"
      )
  } else {
    # Preserve individual sample-level records.
    label_df <- facies
  }

  plot +
    ggplot2::geom_text(
      data = label_df,
      ggplot2::aes(
        x = diamond_x,
        y = diamond_y,
        label = water_type
      ),
      inherit.aes = FALSE,
      size = label_size,
      vjust = -0.8,
      check_overlap = TRUE,
      show.legend = FALSE
    )
}

#' Piper Shape Scale
#'
#' Creates a discrete shape scale for Piper diagrams.
#'
#' @param values Vector containing shape categories.
#' @param name Legend title.
#'
#' @return A ggplot2 shape scale.
#'
#' @noRd
.scale_piper_shape <- function(
  values,
  name = NULL
) {
  categories <- sort(
    unique(
      as.character(
        stats::na.omit(values)
      )
    )
  )

  available_shapes <- c(
    16,
    17,
    15,
    18,
    3,
    4,
    8,
    7,
    9,
    10,
    11,
    12
  )

  if (length(categories) > length(available_shapes)) {
    rlang::abort(
      paste0(
        "Piper shape mapping supports at most ",
        length(available_shapes),
        " categories."
      )
    )
  }

  shape_values <- stats::setNames(
    available_shapes[seq_along(categories)],
    categories
  )

  ggplot2::scale_shape_manual(
    name = name,
    values = shape_values,
    na.value = 1
  )
}


#' Add Piper Point Layer
#'
#' Adds points to a Piper diagram using independently
#' configurable color, shape, and analyte-based size.
#'
#' @noRd
.add_piper_points <- function(
  plot,
  data,
  x,
  y,
  location_col,
  color_col = NULL,
  shape_col = NULL,
  scale_col = NULL,
  alpha = 0.7,
  point_size = 3
) {
  if (is.null(color_col)) {
    color_col <- location_col
  }

  required_cols <- c(
    x,
    y,
    color_col
  )

  if (!is.null(shape_col)) {
    required_cols <- c(
      required_cols,
      shape_col
    )
  }

  if (!is.null(scale_col)) {
    required_cols <- c(
      required_cols,
      scale_col
    )
  }

  .validate_required_cols(
    data,
    unique(required_cols)
  )

  aes_args <- list(
    x = rlang::sym(x),
    y = rlang::sym(y),
    colour = rlang::sym(color_col)
  )

  # --------------------------------------------------
  # Shape mapping
  # --------------------------------------------------

  if (!is.null(shape_col)) {
    aes_args$shape <- rlang::expr(
      factor(
        !!rlang::sym(shape_col),
        exclude = NULL
      )
    )
  }

  # --------------------------------------------------
  # Size mapping
  # --------------------------------------------------

  if (!is.null(scale_col)) {
    aes_args$size <- rlang::sym(
      scale_col
    )
  }

  mapping <- do.call(
    ggplot2::aes,
    aes_args
  )

  layer_args <- list(
    data = data,
    mapping = mapping,
    alpha = alpha,
    inherit.aes = FALSE
  )

  if (is.null(scale_col)) {
    layer_args$size <- point_size
  }

  plot +
    do.call(
      ggplot2::geom_point,
      layer_args
    )
}

#' Get Piper Scaling Analyte Label
#'
#' @noRd
.piper_scale_label <- function(
  scale_analyte
) {
  if (is.null(scale_analyte)) {
    return(NULL)
  }

  metadata <- analyte_tbl |>
    dplyr::filter(
      analyte_id == scale_analyte
    )

  if (nrow(metadata) != 1L) {
    return(scale_analyte)
  }

  paste0(
    metadata$analyte,
    " (",
    metadata$std_unit,
    ")"
  )
}

#' Add Piper Diagram Labels
#'
#' @noRd
.add_piper_labels <- function(
  plot,
  label_size = 3,
  x_cation_label = "Ca^{\"2+\"}",
  y_cation_label = "Mg^{\"2+\"}",
  z_cation_label = "Na^{\"+\"} + K^{\"+\"}",
  x_anion_label = "Cl^{\"-\"}",
  y_anion_label = "HCO[3]^{\"-\"}",
  z_anion_label = "SO[4]^{\"2-\"}",
  x_z_anion_label = "SO[4]^{\"2-\"} + Cl^{\"-\"}",
  x_y_cation_label = "Ca^{\"2+\"} + Mg^{\"2+\"}"
) {
  positions <- .piper_chemical_label_positions()

  label_values <- c(
    x_cation = x_cation_label,
    y_cation = y_cation_label,
    z_cation = z_cation_label,
    x_anion = x_anion_label,
    y_anion = y_anion_label,
    z_anion = z_anion_label,
    x_z_anion = x_z_anion_label,
    x_y_cation = x_y_cation_label
  )

  labels <- positions |>
    dplyr::mutate(
      label = unname(
        label_values[axis]
      )
    )

  plot +
    ggplot2::geom_text(
      data = labels,
      ggplot2::aes(
        x = x,
        y = y,
        label = label,
        angle = angle
      ),
      parse = TRUE,
      inherit.aes = FALSE,
      size = label_size
    )
}

#' Generate Piper Diagram Framework
#'
#' Creates the geometric boundaries for the cation triangle,
#' anion triangle, and central Piper diamond.
#'
#' @return
#' A tibble containing line segment coordinates and diagram
#' identifiers.
#'
#' @noRd
.piper_framework <- function() {
  h <- 50 * sqrt(3)

  bottom <- 10 * sqrt(3)

  left <- c(60, bottom + h)
  right <- c(160, bottom + h)
  top <- c(110, bottom + 2 * h)
  lower <- c(110, bottom)

  tibble::tribble(
    ~diagram  , ~x       , ~y       , ~xend    , ~yend    ,

    "cation"  ,        0 ,        0 ,      100 ,        0 ,
    "cation"  ,      100 ,        0 ,       50 , h        ,
    "cation"  ,       50 , h        ,        0 ,        0 ,

    "anion"   ,      120 ,        0 ,      220 ,        0 ,
    "anion"   ,      220 ,        0 ,      170 , h        ,
    "anion"   ,      170 , h        ,      120 ,        0 ,

    "diamond" , lower[1] , lower[2] , left[1]  , left[2]  ,
    "diamond" , left[1]  , left[2]  , top[1]   , top[2]   ,
    "diamond" , top[1]   , top[2]   , right[1] , right[2] ,
    "diamond" , right[1] , right[2] , lower[1] , lower[2]
  )
}

#' Generate Ternary Gridlines
#'
#' @param x_offset Horizontal triangle offset.
#' @param interval Percentage interval.
#'
#' @return
#' Tibble containing gridline segments.
#'
#' @noRd
.piper_ternary_grid <- function(
  x_offset = 0,
  interval = 20
) {
  h <- 50 * sqrt(3)

  values <- seq(
    interval,
    100 - interval,
    by = interval
  )

  purrr::map_dfr(
    values,
    function(p) {
      q <- p / 100

      tibble::tibble(
        component = c(
          "left",
          "top",
          "right"
        ),

        percentage = p,

        x = x_offset +
          c(
            100 * (1 - q),
            50 * q,
            100 * q
          ),

        y = c(
          0,
          h * q,
          0
        ),

        xend = x_offset +
          c(
            50 * (1 - q),
            100 - 50 * q,
            50 + 50 * q
          ),

        yend = c(
          h * (1 - q),
          h * q,
          h * (1 - q)
        )
      )
    }
  )
}

#' Generate Piper Diamond Gridlines
#'
#' Creates two families of parallel gridlines within
#' the central Piper diamond.
#'
#' Each gridline connects two points on the diamond
#' boundary using linear interpolation.
#'
#' @param interval Percentage grid spacing.
#'
#' @return
#' A tibble containing diamond gridline segments.
#'
#' @noRd
.piper_diamond_grid <- function(
  interval = 20
) {
  h <- 50 * sqrt(3)

  bottom <- 10 * sqrt(3)

  # Diamond vertices
  B <- c(110, bottom)
  L <- c(60, bottom + h)
  R <- c(160, bottom + h)
  T <- c(110, bottom + 2 * h)

  values <- seq(
    interval,
    100 - interval,
    by = interval
  )

  interpolate <- function(a, b, q) {
    a + q * (b - a)
  }

  purrr::map_dfr(
    values,
    function(p) {
      q <- p / 100

      # Family 1:
      # Connect bottom-left to top-right
      p1 <- interpolate(B, L, q)
      p2 <- interpolate(R, T, q)

      # Family 2:
      # Connect bottom-right to top-left
      p3 <- interpolate(B, R, q)
      p4 <- interpolate(L, T, q)

      tibble::tibble(
        component = c(
          "cation",
          "anion"
        ),

        percentage = p,

        x = c(
          p1[1],
          p3[1]
        ),

        y = c(
          p1[2],
          p3[2]
        ),

        xend = c(
          p2[1],
          p4[1]
        ),

        yend = c(
          p2[2],
          p4[2]
        )
      )
    }
  )
}

#' Build Piper Diagram Geometry
#'
#' @param grid_interval Percentage spacing between gridlines.
#'
#' @return
#' List containing boundaries and gridlines.
#'
#' @noRd
.piper_geometry <- function(
  grid_interval = 20
) {
  if (
    !is.numeric(grid_interval) ||
      length(grid_interval) != 1 ||
      !is.finite(grid_interval) ||
      grid_interval <= 0 ||
      grid_interval >= 100
  ) {
    rlang::abort(
      "`grid_interval` must be between 0 and 100."
    )
  }

  list(
    boundaries = .piper_framework(),

    cation_grid = .piper_ternary_grid(
      x_offset = 0,
      interval = grid_interval
    ),

    anion_grid = .piper_ternary_grid(
      x_offset = 120,
      interval = grid_interval
    ),

    diamond_grid = .piper_diamond_grid(
      interval = grid_interval
    )
  )
}

#' Generate Piper Percentage Labels
#'
#' Generates percentage labels for the cation triangle,
#' anion triangle, and central Piper diamond.
#'
#' Labels are positioned along diagram boundaries and
#' displaced outward using perpendicular offsets.
#'
#' @param grid_interval Percentage interval between labels.
#' @param triangle_offset Perpendicular offset for triangle labels.
#' @param diamond_offset Perpendicular offset for diamond labels.
#'
#' @return
#' A tibble containing diagram, axis, percentage,
#' label, x, y, and angle.
#'
#' @noRd
.piper_percentage_labels <- function(
  grid_interval = 20,
  triangle_offset = 5,
  diamond_offset = 5
) {
  if (
    !is.numeric(grid_interval) ||
      length(grid_interval) != 1L ||
      !is.finite(grid_interval) ||
      grid_interval <= 0 ||
      grid_interval >= 100
  ) {
    rlang::abort(
      "`grid_interval` must be between 0 and 100."
    )
  }

  h <- 50 * sqrt(3)
  bottom <- 10 * sqrt(3)

  values <- seq(
    grid_interval,
    100 - grid_interval,
    by = grid_interval
  )

  # --------------------------------------------------
  # Define diagram edges
  #
  # Each edge is directed so its left-hand normal
  # points outside the corresponding diagram.
  # --------------------------------------------------

  edges <- tibble::tribble(
    ~diagram       , ~axis              , ~x1 , ~y1            , ~x2   , ~y2 ,
    ~reverse_label ,

    # Cation triangle
    "cation"       , "calcium"          ,
               100 ,                  0 ,   0 ,              0 , TRUE  ,

    "cation"       , "magnesium"        ,
                 0 ,                  0 ,  50 , h              , FALSE ,

    "cation"       , "sodium_potassium" ,
                50 , h                  , 100 ,              0 , FALSE ,

    # Anion triangle
    "anion"        , "chloride"         ,
               220 ,                  0 , 120 ,              0 , FALSE ,

    "anion"        , "bicarbonate"      ,
               120 ,                  0 , 170 , h              , TRUE  ,

    "anion"        , "sulfate"          ,
               170 , h                  , 220 ,              0 , FALSE ,

    # Diamond
    "diamond"      , "left_lower"       ,
               110 , bottom             ,  60 , bottom + h     , TRUE  ,

    "diamond"      , "left_upper"       ,
                60 , bottom + h         , 110 , bottom + 2 * h , FALSE ,

    "diamond"      , "right_upper"      ,
               110 , bottom + 2 * h     , 160 , bottom + h     , FALSE ,

    "diamond"      , "right_lower"      ,
               160 , bottom + h         , 110 , bottom         , TRUE
  )

  # --------------------------------------------------
  # Generate labels for each edge
  # --------------------------------------------------

  purrr::pmap_dfr(
    edges,
    function(
      diagram,
      axis,
      x1,
      y1,
      x2,
      y2,
      reverse_label
    ) {
      q <- values / 100

      # Interpolate along boundary
      x <- x1 + q * (x2 - x1)
      y <- y1 + q * (y2 - y1)

      # Determine diagram center
      center <- switch(
        diagram,

        cation = c(
          50,
          h / 3
        ),

        anion = c(
          170,
          h / 3
        ),

        diamond = c(
          110,
          bottom + h
        )
      )

      # Determine offset distance
      offset <- if (diagram == "diamond") {
        diamond_offset
      } else {
        triangle_offset
      }

      # Move labels outward
      coords <- .offset_piper_label(
        x = x,
        y = y,
        dx = x2 - x1,
        dy = y2 - y1,
        center_x = center[1],
        center_y = center[2],
        distance = offset
      )

      label_values <- if (reverse_label) {
        100 - values
      } else {
        values
      }

      tibble::tibble(
        diagram = diagram,
        axis = axis,
        percentage = values,
        label = as.character(label_values),
        x = coords$x,
        y = coords$y,
        angle = 0
      )
    }
  )
}

#' Generate Piper Chemical Label Positions
#'
#' @param triangle_offset Offset from triangle boundaries.
#' @param diamond_offset Offset from diamond boundaries.
#'
#' @return A tibble containing label coordinates.
#'
#' @noRd
.piper_chemical_label_positions <- function(
  triangle_offset = 15,
  diamond_offset = 15
) {
  h <- 50 * sqrt(3)
  bottom <- 10 * sqrt(3)

  edges <- tibble::tribble(
    ~axis        , ~diagram       , ~x1 , ~y1 , ~x2 , ~y2 , ~angle ,

    "x_cation"   , "cation"       ,
             100 ,              0 ,   0 ,   0 ,   0 ,

    "y_cation"   , "cation"       ,
               0 ,              0 ,  50 , h   ,  60 ,

    "z_cation"   , "cation"       ,
              50 , h              , 100 ,   0 , -60 ,

    "x_anion"    , "anion"        ,
             220 ,              0 , 120 ,   0 ,   0 ,

    "y_anion"    , "anion"        ,
             120 ,              0 , 170 , h   ,  60 ,

    "z_anion"    , "anion"        ,
             170 , h              , 220 ,   0 , -60 ,

    "x_z_anion"  , "diamond"      ,
              60 , bottom + h     ,
             110 , bottom + 2 * h ,  60 ,

    "x_y_cation" , "diamond"      ,
             110 , bottom + 2 * h ,
             160 , bottom + h     , -60
  )

  purrr::pmap_dfr(
    edges,
    function(
      axis,
      diagram,
      x1,
      y1,
      x2,
      y2,
      angle
    ) {
      x <- (x1 + x2) / 2
      y <- (y1 + y2) / 2

      center <- switch(
        diagram,
        cation = c(50, h / 3),
        anion = c(170, h / 3),
        diamond = c(110, bottom + h)
      )

      distance <- if (diagram == "diamond") {
        diamond_offset
      } else {
        triangle_offset
      }

      coords <- .offset_piper_label(
        x = x,
        y = y,
        dx = x2 - x1,
        dy = y2 - y1,
        center_x = center[1],
        center_y = center[2],
        distance = distance
      )

      tibble::tibble(
        axis = axis,
        x = coords$x,
        y = coords$y,
        angle = angle
      )
    }
  )
}

#' Offset Piper Label Coordinates
#'
#' Moves label coordinates perpendicular to a diagram
#' boundary, away from the diagram interior.
#'
#' Supports vectorized label coordinates with scalar or
#' vectorized boundary direction components.
#'
#' @param x,y Original label coordinates.
#' @param dx,dy Boundary direction vector.
#' @param center_x,center_y Interior reference point.
#' @param distance Outward offset distance.
#'
#' @return
#' A tibble containing adjusted x and y coordinates.
#'
#' @noRd
.offset_piper_label <- function(
  x,
  y,
  dx,
  dy,
  center_x,
  center_y,
  distance = 5
) {
  if (
    !is.numeric(distance) ||
      length(distance) != 1L ||
      !is.finite(distance) ||
      distance < 0
  ) {
    rlang::abort(
      "`distance` must be a finite non-negative number."
    )
  }

  n <- length(x)

  if (length(y) != n) {
    rlang::abort(
      "`x` and `y` must have equal lengths."
    )
  }

  # Expand scalar direction components.
  dx <- rep_len(dx, n)
  dy <- rep_len(dy, n)

  center_x <- rep_len(center_x, n)
  center_y <- rep_len(center_y, n)

  segment_length <- sqrt(
    dx^2 + dy^2
  )

  if (
    any(!is.finite(segment_length)) ||
      any(segment_length <= 0)
  ) {
    rlang::abort(
      "Boundary direction vectors must be finite and nonzero."
    )
  }

  # Calculate unit normals.
  nx <- -dy / segment_length
  ny <- dx / segment_length

  # Vectors pointing from the diagram center
  # toward each label position.
  vx <- x - center_x
  vy <- y - center_y

  # Determine whether each normal points inward.
  inward <- (nx * vx + ny * vy) < 0

  # Reverse inward-facing normals.
  nx[inward] <- -nx[inward]
  ny[inward] <- -ny[inward]

  tibble::tibble(
    x = x + distance * nx,
    y = y + distance * ny
  )
}

#' Add Piper Percentage Labels
#'
#' @param plot A ggplot object.
#' @param grid_interval Percentage spacing.
#' @param size Text size.
#'
#' @return A ggplot object.
#'
#' @noRd
.add_piper_percentage_labels <- function(
  plot,
  grid_interval = 20,
  size = 2.5
) {
  labels <- .piper_percentage_labels(
    grid_interval = grid_interval
  )

  plot +
    ggplot2::geom_text(
      data = labels,
      ggplot2::aes(
        x = x,
        y = y,
        label = label
      ),
      inherit.aes = FALSE,
      size = size,
      colour = "grey35",
      show.legend = FALSE
    )
}

#' Piper Diagram Theme
#'
#' Provides consistent formatting for Piper diagrams.
#'
#' @param base_size Base text size.
#' @param legend_position Legend position.
#'
#' @return A ggplot2 theme.
#'
#' @noRd
.theme_piper <- function(
  base_size = 11,
  legend_position = "right"
) {
  ggplot2::theme_void(
    base_size = base_size
  ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        hjust = 0.5,
        face = "bold",
        size = base_size + 3,
        margin = ggplot2::margin(b = 12)
      ),
      plot.subtitle = ggplot2::element_text(
        hjust = 0.5,
        size = base_size
      ),
      legend.position = legend_position,
      legend.title = ggplot2::element_text(
        face = "bold",
        size = base_size
      ),
      legend.text = ggplot2::element_text(
        size = base_size - 1
      ),
      legend.key = ggplot2::element_blank(),
      legend.spacing.y = grid::unit(
        0.25,
        "cm"
      ),
      plot.margin = ggplot2::margin(
        t = 15,
        r = 25,
        b = 15,
        l = 25
      )
    )
}

#' Animate Piper Diagrams
#'
#' Creates an animated Piper diagram showing changes
#' in hydrochemical composition through sampling events.
#'
#' Static and animated diagrams share the same plotting
#' framework, chemical labels, and point aesthetics.
#'
#' @param df An env_schema object.
#' @param grid_interval Percentage grid spacing.
#'
#' @inheritDotParams piper_plot
#'
#' @return A gganimate plot object.
#'
#' @export
piper_animate <- function(
  df,
  x_cation = "calcium",
  y_cation = "magnesium",
  z_cation = c(
    "sodium",
    "potassium"
  ),
  x_anion = "chloride",
  y_anion = "bicarbonate",
  z_anion = "sulfate",
  facies_labels = c("none", "unique", "all"),
  facies_threshold = 50,
  facies_label_size = 2.5,
  scale_analyte = NULL,
  color_col = NULL,
  shape_col = NULL,
  grid_interval = 20,
  alpha = 0.7,
  point_size = 3,
  max_point_size = 8,
  label_size = 3,
  percentage_label_size = 2.5,
  x_cation_label = "Ca^{\"2+\"}",
  y_cation_label = "Mg^{\"2+\"}",
  z_cation_label = "Na^{\"+\"} + K^{\"+\"}",
  x_anion_label = "Cl^{\"-\"}",
  y_anion_label = "HCO[3]^{\"-\"}",
  z_anion_label = "SO[4]^{\"2-\"}",
  x_z_anion_label = "SO[4]^{\"2-\"} + Cl^{\"-\"}",
  x_y_cation_label = "Ca^{\"2+\"} + Mg^{\"2+\"}",
  title = NULL
) {
  if (!requireNamespace("gganimate", quietly = TRUE)) {
    stop(
      "Package 'gganimate' is required for animation.",
      call. = FALSE
    )
  }
  validate_env_schema(df)

  sample_date_col <- sample_date_var(df)

  piper_df <- .prepare_piper_plot_data(
    df = df,
    x_cation = x_cation,
    y_cation = y_cation,
    z_cation = z_cation,
    x_anion = x_anion,
    y_anion = y_anion,
    z_anion = z_anion,
    scale_analyte = scale_analyte,
    color_col = color_col,
    shape_col = shape_col
  )

  p <- .build_piper_base(
    piper_df = piper_df,
    location_col = location_var(df),
    color_col = color_col,
    shape_col = shape_col,
    scale_analyte = scale_analyte,
    grid_interval = grid_interval,
    facies_labels = facies_labels,
    facies_threshold = facies_threshold,
    facies_label_size = facies_label_size,
    alpha = alpha,
    point_size = point_size,
    max_point_size = max_point_size,
    label_size = label_size,
    percentage_label_size = percentage_label_size,
    x_cation_label = x_cation_label,
    y_cation_label = y_cation_label,
    z_cation_label = z_cation_label,
    x_anion_label = x_anion_label,
    y_anion_label = y_anion_label,
    z_anion_label = z_anion_label,
    x_z_anion_label = x_z_anion_label,
    x_y_cation_label = x_y_cation_label,
    title = title
  )

  p +
    gganimate::transition_states(
      states = !!rlang::sym(sample_date_col),
      transition_length = 0,
      state_length = 1,
      wrap = FALSE
    ) +
    ggplot2::labs(
      subtitle = "Sample Date: {closest_state}"
    )
}

#' Create Piper Diagram Base Plot
#'
#' @param grid_interval Percentage grid spacing.
#' @param percentage_label_size Percentage label size.
#'
#' @return A ggplot object.
#'
#' @noRd
.ggplot_piper <- function(
  grid_interval = 20,
  percentage_label_size = 2.5
) {
  geometry <- .piper_geometry(
    grid_interval = grid_interval
  )

  gridlines <- dplyr::bind_rows(
    geometry$cation_grid,
    geometry$anion_grid,
    geometry$diamond_grid
  )

  p <- ggplot2::ggplot() +

    ggplot2::geom_segment(
      data = gridlines,
      ggplot2::aes(
        x = x,
        y = y,
        xend = xend,
        yend = yend
      ),
      linewidth = 0.25,
      linetype = "dashed",
      colour = "grey75",
      inherit.aes = FALSE
    ) +

    ggplot2::geom_segment(
      data = geometry$boundaries,
      ggplot2::aes(
        x = x,
        y = y,
        xend = xend,
        yend = yend
      ),
      linewidth = 0.5,
      colour = "grey20",
      inherit.aes = FALSE
    ) +

    ggplot2::coord_equal(
      ratio = 1,
      clip = "off"
    ) +

    .theme_piper()

  p <- .add_piper_percentage_labels(
    plot = p,
    grid_interval = grid_interval,
    size = percentage_label_size
  )

  p
}

#' Schoeller Diagram
#'
#' Creates a Schoeller diagram for comparing major-ion chemistry among
#' groundwater or surface water samples.
#'
#' `schoeller_plot()` is an S3 generic that supports both raw data
#' frames and `env_schema` objects.
#'
#' For data frames, environmental column mappings must be supplied.
#' For `env_schema` objects, mapped schema fields are used automatically.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A ggplot object.
#'
#' @export
schoeller_plot <- function(df, ...) {
  UseMethod("schoeller_plot")
}

#' @rdname schoeller_plot
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @details
#' For data frames, `schoeller_plot()` first converts the supplied
#' data to an `env_schema` object using the specified column mappings
#' and then dispatches to [schoeller_plot.env_schema()].
#'
#' @export
schoeller_plot.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  schoeller_plot(df, ...)
}


#' @rdname schoeller_plot
#'
#' @param df Environmental chemistry data.
#'
#' @param facet_var Column used for faceting. Must be either the mapped
#' location field or mapped sample_date field. Defaults to the mapped location field.
#'
#' @param title Optional plot title.
#'
#' @param linewidth Line width.
#'
#' @details
#' Schoeller diagrams display major-ion concentrations on a
#' logarithmic scale and are commonly used to compare water
#' chemistry among locations and sampling events.
#'
#' Major-ion concentrations are converted to milliequivalents
#' per liter (meq/L) and plotted as connected profiles across
#' standard hydrochemical ion categories.
#'
#' Sodium and potassium are combined into a single
#' `"Na + K"` axis following conventional Schoeller diagram
#' practice.
#'
#' Missing analytes are permitted and omitted from the
#' resulting profile.
#'
#' For `env_schema` objects, analyte, result, unit, sample_date,
#' and location fields are determined from schema mappings.
#'
#' @section Faceting:
#'
#' If `facet_var` is the mapped location field,
#' each location is displayed in a separate panel and
#' sample events are drawn as individual profiles.
#'
#' If `facet_var` is the mapped sample_date field,
#' each sampling event is displayed in a separate panel and
#' locations are drawn as individual profiles.
#'
#' @section Validation:
#'
#' Input data are validated for:
#'
#' \itemize{
#'   \item analyte resolution;
#'   \item supported analytical units;
#'   \item major-ion chemistry availability;
#'   \item successful conversion to milliequivalents.
#' }
#'
#' @examples
#' data(gw)
#'
#' schoeller_plot(gw)
#'
#'
#' schoeller_plot(
#'   gw,
#'   facet_var = sample_date_var(gw)
#' )
#'
#' schoeller_plot(
#'   gw,
#'   title = "Major Ion Chemistry",
#'   linewidth = 1.5
#' )
#'
#' @export
schoeller_plot.env_schema <- function(
  df,
  facet_var = NULL,
  title = NULL,
  linewidth = 1,
  ...
) {
  location_col <- location_var(df)

  sample_date_col <- sample_date_var(df)

  if (is.null(facet_var)) {
    facet_var <- location_col
  }

  if (!facet_var %in% names(df)) {
    cli::cli_abort(
      "{.field {facet_var}} not found in {.arg df}."
    )
  }

  if (!facet_var %in% c(location_col, sample_date_col)) {
    cli::cli_abort(
      c(
        "{.arg facet_var} must be either",
        "{.val {location_col}} or",
        "{.val {sample_date_col}}."
      )
    )
  }

  df_plot <- df |>
    schoeller_data()

  p <- .build_schoeller_base(
    df_plot = df_plot,
    location_col = location_col,
    sample_date_col = sample_date_col,
    facet_var = facet_var,
    title = title,
    linewidth = linewidth
  )

  p
}

#' Prepare Schoeller Line Groups
#'
#' Splits each Schoeller profile into contiguous
#' runs of valid, positive concentrations.
#'
#' @noRd
.prepare_schoeller_line_groups <- function(
  df,
  location_col,
  sample_date_col
) {
  axis_levels <- c(
    "Ca",
    "Mg",
    "Na + K",
    "Cl",
    "SO4",
    "Alk"
  )

  df |>
    dplyr::mutate(
      schoeller_axis = factor(
        as.character(schoeller_axis),
        levels = axis_levels,
        ordered = TRUE
      ),
      .schoeller_plot_result = dplyr::if_else(
        is.finite(analysis_result) &
          analysis_result > 0,
        analysis_result,
        NA_real_
      )
    ) |>
    dplyr::group_by(
      dplyr::across(
        dplyr::all_of(
          c(location_col, sample_date_col)
        )
      )
    ) |>
    dplyr::arrange(
      schoeller_axis,
      .by_group = TRUE
    ) |>
    dplyr::mutate(
      .schoeller_run = cumsum(
        is.na(.schoeller_plot_result)
      )
    ) |>
    dplyr::ungroup()
}

#' @export
schoeller_animate <- function(
  df,
  facet_var = NULL,
  ...
) {
  if (!requireNamespace("gganimate", quietly = TRUE)) {
    stop(
      "Package 'gganimate' is required for animation.",
      call. = FALSE
    )
  }
  location_col <- location_var(df)

  sample_date_col <- sample_date_var(df)

  if (is.null(facet_var)) {
    facet_var <- location_col
  }

  plot_data <- schoeller_data(
    df,
    ...
  )

  .build_schoeller_base(
    df_plot = plot_data,
    location_col = location_col,
    sample_date_col = sample_date_col,
    facet_var = facet_var
  ) +

    gganimate::transition_states(
      states = !!rlang::sym(sample_date_col)
    ) +

    labs(
      subtitle = "{closest_state}"
    )
}

#' Build Schoeller base plot
#'
#' @noRd
.build_schoeller_base <- function(
  df_plot,
  location_col,
  sample_date_col,
  facet_var,
  title = NULL,
  linewidth = 1
) {
  group_col <- if (
    identical(
      facet_var,
      location_col
    )
  ) {
    sample_date_col
  } else {
    location_col
  }

  df_plot <- .prepare_schoeller_line_groups(
    df = df_plot,
    location_col = location_col,
    sample_date_col = sample_date_col
  )

  ggplot2::ggplot(
    df_plot,
    ggplot2::aes(
      x = schoeller_axis,
      y = .schoeller_plot_result,
      group = interaction(
        .data[[location_col]],
        .data[[sample_date_col]],
        .schoeller_run,
        drop = TRUE
      ),
      colour = factor(
        .data[[group_col]]
      )
    )
  ) +

    ggplot2::geom_line(
      linewidth = linewidth,
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      size = 1.5,
      na.rm = TRUE,
      show.legend = FALSE
    ) +
    ggplot2::scale_y_log10(
      labels = scales::label_number()
    ) +

    ggplot2::facet_wrap(
      stats::reformulate(
        facet_var
      )
    ) +

    ggplot2::theme_bw() +

    ggplot2::labs(
      title = title,
      x = NULL,
      y = "Concentration (meq/L)",
      colour = NULL
    ) +
    .scale_color_env() +
    ggplot2::guides(
      colour = ggplot2::guide_legend(
        title = tools::toTitleCase(
          gsub("_", " ", group_col)
        )
      )
    )
}

#' Stiff Diagram
#'
#' Creates Stiff diagrams for visualization and comparison of
#' major-ion water chemistry.
#'
#' `stiff_plot()` is an S3 generic that supports both raw data
#' frames and `env_schema` objects.
#'
#' For data frames, environmental column mappings must be supplied.
#' For `env_schema` objects, mapped schema fields are used automatically.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A named list of ggplot objects. One Stiff diagram is produced
#' for each value of `group_var`.
#'
#' @export
stiff_plot <- function(df, ...) {
  UseMethod("stiff_plot")
}

#' @rdname stiff_plot
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @details
#' For data frames, `stiff_plot()` first converts the supplied
#' data to an `env_schema` object using the specified column mappings
#' and then dispatches to [stiff_plot.env_schema()].
#'
#' @export
stiff_plot.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  stiff_plot(df, ...)
}

#' @rdname stiff_plot
#'
#' @param df Environmental chemistry data.
#'
#' @param scale_analyte Optional analyte used to scale polygon fill.
#'
#' @param group_var Variable used to split the data into individual
#' Stiff diagrams.
#'
#' @param facet_var Variable used for faceting within each plot.
#'
#' @param stiff_limit Maximum absolute x-axis extent expressed in
#' milliequivalents per liter (meq/L). If `NULL`, the limit is
#' determined automatically from the data.
#'
#' @param stiff_breaks Grid spacing used for x-axis and reference
#' lines.
#'
#' @param lines Logical. If `TRUE`, horizontal reference lines are
#' drawn through each ion category.
#'
#' @param title Optional plot title.
#'
#' @details
#' Stiff diagrams display major-ion chemistry as a polygon whose
#' shape reflects relative ionic composition.
#'
#' Major-ion analytes are converted to milliequivalents per liter
#' (meq/L) and transformed into standard Stiff-diagram coordinates.
#'
#' Cations are plotted on the left side of the diagram and anions
#' are plotted on the right side.
#'
#' Similar polygon shapes generally indicate similar hydrochemical
#' characteristics, making Stiff diagrams useful for evaluating:
#'
#' \itemize{
#'   \item spatial variability;
#'   \item temporal trends;
#'   \item groundwater mixing;
#'   \item hydrochemical facies;
#'   \item geochemical evolution.
#' }
#'
#' For `env_schema` objects, analyte, result, unit, sample_date,
#' and location fields are obtained directly from schema mappings.
#'
#' @section Grouping:
#'
#' `group_var` controls how data are divided into separate
#' Stiff diagrams.
#'
#' By default, one plot is generated per location.
#'
#' If `group_var` is set to the mapped sample_date field, one plot is
#' generated per sampling event.
#'
#' @section Faceting:
#'
#' `facet_var` controls the panels displayed within each Stiff
#' diagram plot.
#'
#' By default, individual sampling events are shown as separate
#' facets.
#'
#' @section Scaling:
#'
#' When `scale_analyte` is supplied, polygon fill colour is scaled
#' using values of the selected analyte.
#'
#' This is often useful for displaying Total Dissolved Solids (TDS)
#' or another indicator parameter alongside hydrochemical facies.
#'
#' @examples
#' data(gw)
#'
#' stiff_plot(gw)
#'
#' stiff_plot(
#'   gw,
#'   lines = TRUE
#' )
#'
#' stiff_plot(
#'   gw,
#'   scale_analyte = "Total Dissolved Solids"
#' )
#'
#' stiff_plot(
#'   gw,
#'   group_var = sample_date_var(gw)
#' )
#'
#' @return
#' A named list of ggplot objects. One Stiff diagram is produced
#' for each value of `group_var`.
#'
#' @export

stiff_plot.env_schema <- function(
  df,
  scale_analyte = NULL,
  group_var = NULL,
  group_filter = NULL,
  facet_var = NULL,
  stiff_limit = NULL,
  stiff_breaks = 1,
  ncol = 3,
  lines = FALSE,
  title = NULL,
  ...
) {
  validate_env_schema(df)

  location_col <- location_var(df)

  sample_date_col <- sample_date_var(df)

  if (is.null(group_var)) {
    group_var <- location_col
  }

  if (is.null(facet_var)) {
    facet_var <- sample_date_col
  }

  if (!facet_var %in% names(df)) {
    cli::cli_abort(
      "{.field {facet_var}} not found in {.arg df}."
    )
  }

  if (!group_var %in% names(df)) {
    cli::cli_abort(
      "{.field {group_var}} not found in {.arg df}."
    )
  }

  if (!facet_var %in% c(location_col, sample_date_col)) {
    cli::cli_abort(
      c(
        "{.arg facet_var} must be either",
        "{.val {location_col}} or",
        "{.val {sample_date_col}}."
      )
    )
  }

  if (!group_var %in% c(location_col, sample_date_col)) {
    cli::cli_abort(
      c(
        "{.arg group_var} must be either",
        "{.val {location_col}} or",
        "{.val {sample_date_col}}."
      )
    )
  }

  if (
    !is.null(group_filter) &&
      length(group_filter) > 0
  ) {
    df <- df |>

      dplyr::filter(
        .data[[group_var]] %in%
          group_filter
      )
  }

  if (nrow(df) == 0) {
    cli::cli_warn(
      "No records available after filtering."
    )

    return(NULL)
  }

  if (is.null(stiff_limit)) {
    all_stiff <- stiff_data(
      df,
      scale_analyte = scale_analyte
    )

    valid_x <- abs(all_stiff$stiff_x)

    valid_x <- valid_x[
      is.finite(valid_x)
    ]

    stiff_limit <- if (length(valid_x) == 0L) {
      1
    } else {
      max(1, ceiling(max(valid_x)))
    }
  }

  plots <- split(
    df,
    df[[group_var]]
  ) |>
    purrr::imap(
      ~ .stiff_plot(
        df = .x,
        group_name = .y,
        location_col = location_col,
        sample_date_col = sample_date_col,
        scale_analyte = scale_analyte,
        facet_var = facet_var,
        group_var = group_var,
        stiff_limit = stiff_limit,
        stiff_breaks = stiff_breaks,
        lines = lines,
        ncol = ncol,
        title = title
      )
    )
  plots <- purrr::compact(
    plots
  )
  if (length(plots) == 0) {
    return(NULL)
  }
  if (length(plots) == 1) {
    return(
      plots[[1]]
    )
  }

  plots
}

#' Helper function for Stiff Diagrams
#'
#' @noRd
.stiff_plot <- function(
  df,
  location_col,
  sample_date_col,
  group_name,
  scale_analyte,
  facet_var,
  group_var,
  lines,
  stiff_limit,
  stiff_breaks,
  ncol,
  title
) {
  stiff_data <- df |>
    stiff_data(
      scale_analyte = scale_analyte
    )

  if (nrow(stiff_data) == 0) {
    cli::cli_warn(
      "No valid major-ion chemistry available for plotting."
    )

    return(NULL)
  }

  .build_stiff_plot(
    df = stiff_data,
    location_col = location_col,
    sample_date_col = sample_date_col,
    facet_var = facet_var,
    group_var = group_var,
    group_name = group_name,
    lines = lines,
    title = title,
    scale_analyte = scale_analyte,
    stiff_limit = stiff_limit,
    stiff_breaks = stiff_breaks,
    ncol = ncol
  )
}

#' Helper function for Stiff Diagrams
#'
#' @noRd

.build_stiff_plot <- function(
  df,
  location_col,
  sample_date_col,
  facet_var,
  group_var,
  group_name,
  lines,
  title,
  scale_analyte,
  stiff_limit,
  stiff_breaks,
  ncol = 3
) {
  plot_title <- if (is.null(title)) {
    as.character(group_name)
  } else {
    title
  }

  if (is.null(stiff_limit)) {
    stiff_limit <- ceiling(
      max(abs(df$stiff_x), na.rm = TRUE)
    )

    stiff_limit <- max(
      stiff_limit,
      1
    )
  }

  grid_breaks <- setdiff(seq(-stiff_limit, stiff_limit, by = stiff_breaks), 0)

  if (max(abs(df$stiff_x), na.rm = TRUE) > stiff_limit) {
    cli::cli_warn(
      "Some samples exceed {.arg stiff_limit} and will be truncated."
    )
  }

  p <- ggplot2::ggplot(
    df,
    ggplot2::aes(
      x = stiff_x,
      y = stiff_y,
      group = interaction(
        .data[[location_col]],
        .data[[sample_date_col]]
      )
    )
  ) +
    ggplot2::geom_vline(
      xintercept = grid_breaks,
      colour = "grey85",
      linewidth = 0.2
    )

  if (!is.null(scale_analyte)) {
    p <- p +
      ggplot2::geom_polygon(
        ggplot2::aes(
          fill = scale_value,
          group = interaction(
            .data[[location_col]],
            .data[[sample_date_col]]
          )
        ),
        colour = "black"
      ) +
      .scale_fill_env_c(
        name = scale_analyte
      )
  } else {
    p <- p +
      ggplot2::geom_polygon(
        ggplot2::aes(
          group = interaction(
            .data[[location_col]],
            .data[[sample_date_col]]
          )
        ),
        fill = "white",
        colour = "black"
      )
  }

  # draw vertical reference line at 0 meq/L on top.
  p <- p +
    ggplot2::geom_vline(
      xintercept = 0,
      colour = "black",
      linewidth = 0.8
    )

  label_data <- df |>
    dplyr::distinct(
      .data[[facet_var]],
      ion,
      label_side,
      stiff_y
    ) |>
    dplyr::mutate(
      label_x = dplyr::if_else(
        label_side == "left",
        -stiff_limit,
        stiff_limit
      ),
      hjust = dplyr::if_else(
        label_side == "left",
        1,
        0
      )
    )

  p <- p +
    ggplot2::geom_text(
      data = label_data,
      ggplot2::aes(
        x = label_x,
        y = stiff_y,
        label = ion,
        hjust = hjust
      ),
      inherit.aes = FALSE,
      parse = TRUE,
      size = 3
    )

  if (isTRUE(lines)) {
    p <- p +
      ggplot2::geom_segment(
        data = label_data,
        ggplot2::aes(
          x = -stiff_limit,
          xend = stiff_limit,
          y = stiff_y,
          yend = stiff_y
        ),
        inherit.aes = FALSE,
        linetype = "dotted",
        colour = "grey70"
      )
  }

  return(
    p +
      ggplot2::facet_wrap(
        stats::reformulate(facet_var),
        scales = "fixed",
        ncol = ncol
      ) +
      ggplot2::coord_cartesian(
        clip = "off"
      ) +
      ggplot2::scale_x_continuous(
        limits = c(
          -stiff_limit * 1.25,
          stiff_limit * 1.25
        ),
        breaks = seq(
          -stiff_limit,
          stiff_limit,
          by = stiff_breaks
        ),
        labels = abs
      ) +
      ggplot2::labs(
        title = plot_title,
        x = "meq/L",
        y = NULL
      ) +
      ggplot2::theme_bw() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(
          hjust = 0.5
        ),
        plot.margin = ggplot2::margin(
          5.5,
          25,
          5.5,
          25
        ),
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        axis.ticks.y = ggplot2::element_blank(),
        axis.text.y = ggplot2::element_blank(),
        panel.border = ggplot2::element_blank(),
        axis.title.y = ggplot2::element_blank()
      ) +
      ggplot2::theme(
        strip.text = ggplot2::element_text(
          size = 9,
          face = "bold"
        ),
        panel.spacing = grid::unit(
          0.6,
          "lines"
        ),
        plot.margin = ggplot2::margin(
          10,
          20,
          10,
          20
        )
      )
  )
}

#' Durov Diagram
#'
#' Creates a Durov diagram for interpretation of hydrochemical
#' facies, mixing processes, ion exchange, and geochemical
#' evolution.
#'
#' `durov_plot()` is an S3 generic that supports both raw data
#' frames and `env_schema` objects.
#'
#' For data frames, environmental column mappings must be supplied.
#' For `env_schema` objects, mapped schema fields are used
#' automatically.
#'
#' @param df A data frame or `env_schema` object.
#' @param ... Additional arguments passed to methods.
#'
#' @return
#' A ggplot object.
#'
#' @export
durov_plot <- function(df, ...) {
  UseMethod("durov_plot")
}

#' @rdname durov_plot
#'
#' @param location Location identifier column.
#' @param analyte Analyte column.
#' @param result Analytical result column.
#' @param unit Reporting unit column.
#' @param sample_date Sample date column.
#'
#' @details
#' For data frames, `durov_plot()` first converts the supplied
#' data to an `env_schema` object using the specified column
#' mappings and then dispatches to [durov_plot.env_schema()].
#'
#' @export
durov_plot.data.frame <- function(
  df,
  location,
  analyte,
  result,
  unit,
  sample_date,
  ...
) {
  df <- env_schema(
    df,
    location = {{ location }},
    analyte = {{ analyte }},
    result = {{ result }},
    unit = {{ unit }},
    sample_date = {{ sample_date }}
  )

  durov_plot(df, ...)
}


#' @rdname durov_plot
#'
#' @param title Optional plot title.
#'
#' @details
#' Durov diagrams combine cation and anion ternary plots with
#' a central projection field to aid interpretation of
#' hydrochemical facies, mixing trends, ion exchange processes,
#' and geochemical evolution.
#'
#' Major-ion concentrations are converted to milliequivalents
#' per liter (meq/L), normalized to ionic percentages, and
#' transformed into Durov coordinates before plotting.
#'
#' The central Durov projection field uses sodium-plus-potassium
#' percentage of total cations on the horizontal axis and
#' bicarbonate-plus-sulfate percentage of total anions on the
#' vertical axis.
#'
#' The central Durov field may be used to evaluate:
#'
#' \itemize{
#'   \item groundwater recharge processes;
#'   \item mixing between water types;
#'   \item ion exchange reactions;
#'   \item salinization trends;
#'   \item hydrochemical evolution.
#' }
#'
#' For `env_schema` objects, analyte, result, unit, sample_date,
#' and location fields are obtained directly from schema
#' mappings.
#'
#' @section Interpretation:
#'
#' The Durov projection field is divided into nine regions
#' representing characteristic hydrochemical facies and
#' geochemical processes.
#'
#' The upper portion of the projection field represents
#' bicarbonate-sulfate dominated waters, whereas the lower
#' portion represents chloride-dominated waters. The left
#' side represents calcium-dominated waters and the right
#' side represents sodium-potassium dominated waters.
#'
#' These fields should be interpreted as general hydrochemical
#' indicators and evaluated alongside site-specific geological,
#' hydrological, and geochemical information.
#'
#' @section Validation:
#'
#' Input data are validated for:
#'
#' \itemize{
#'   \item major-ion chemistry availability;
#'   \item supported analytical units;
#'   \item successful conversion to milliequivalents;
#'   \item completeness of major-ion chemistry.
#' }
#'
#' @examples
#' data(gw)
#'
#' durov_plot(gw)
#'
#' durov_plot(
#'   gw,
#'   title = "Hydrochemical Facies"
#' )
#'
#' @export
durov_plot.env_schema <- function(
  df,
  show_grid = TRUE,
  grid_interval = 20,
  show_field_numbers = FALSE,
  show_percentage_labels = FALSE,
  percentage_label_size = 2.5,
  point_size = 3,
  title = "Groundwater Hydrochemical Composition",
  ...
) {
  validate_env_schema(df)

  location_col <- location_var(df)

  plot_df <- df |>
    durov_data()

  plot_df <- plot_df |>
    dplyr::filter(
      !is.na(durov_x_plot),
      !is.na(durov_y_plot)
    )

  framework <- .durov_framework()

  # legend_text <- paste(
  #   c(
  #     "Durov Field Interpretation",
  #     "",
  #     paste0(
  #       .durov_field_legend()$field,
  #       ": ",
  #       .durov_field_legend()$interpretation
  #     )
  #   ),
  #   collapse = "\n"
  # )

  p <- ggplot2::ggplot()

  # -------------------------------------------------
  # CATION TRIANGLE
  # -------------------------------------------------

  p <- p +
    ggplot2::geom_path(
      data = framework$cation_triangle,
      ggplot2::aes(
        x,
        y
      )
    ) +

    ggplot2::geom_point(
      data = plot_df,
      ggplot2::aes(
        cation_x,
        cation_y,
        colour = .data[[location_col]]
      ),
      size = point_size,
      show.legend = FALSE
    ) +
    ggplot2::annotate(
      "text",
      x = 105,
      y = -8,
      label = "Ca^{\"2+\"}",
      parse = TRUE
    ) +

    ggplot2::annotate(
      "text",
      x = 90,
      y = 108,
      label = "Mg^{\"2+\"}",
      parse = TRUE
    ) +

    ggplot2::annotate(
      "text",
      x = 100 - 50 * sqrt(3) - 10,
      y = 50,
      label = "Na^{\"+\"} + K^{\"+\"}",
      parse = TRUE
    ) +

    # -------------------------------------------------
    # ANION TRIANGLE
    # -------------------------------------------------

    ggplot2::geom_path(
      data = framework$anion_triangle,
      ggplot2::aes(
        x,
        y
      )
    ) +

    ggplot2::geom_point(
      data = plot_df,
      ggplot2::aes(
        anion_x,
        anion_y,
        colour = .data[[location_col]]
      ),
      size = point_size,
      show.legend = FALSE
    ) +
    ggplot2::annotate(
      "text",
      x = 110,
      y = 108,
      label = "HCO[3]^{\"-\"}",
      parse = TRUE
    ) +

    ggplot2::annotate(
      "text",
      x = 205,
      y = 108,
      label = "SO[4]^{\"2-\"}",
      parse = TRUE
    ) +

    ggplot2::annotate(
      "text",
      x = 150,
      y = 100 + 50 * sqrt(3) + 8,
      label = "Cl^{\"-\"}",
      parse = TRUE
    ) +

    # -------------------------------------------------
    # DUROV SQUARE
    # -------------------------------------------------

    ggplot2::geom_path(
      data = framework$square,
      ggplot2::aes(
        x,
        y
      )
    )

  if (isTRUE(show_grid)) {
    p <- p +
      ggplot2::geom_segment(
        data = framework$square_grid_v,
        ggplot2::aes(
          x = x,
          xend = xend,
          y = y,
          yend = yend
        ),
        linetype = "dashed",
        linewidth = 0.25,
        inherit.aes = FALSE
      ) +

      ggplot2::geom_segment(
        data = framework$square_grid_h,
        ggplot2::aes(
          x = x,
          xend = xend,
          y = y,
          yend = yend
        ),
        linetype = "dashed",
        linewidth = 0.25,
        inherit.aes = FALSE
      )
  }

  p <- p +
    ggplot2::geom_point(
      data = plot_df,
      ggplot2::aes(
        durov_x_plot,
        durov_y_plot,
        colour = .data[[location_col]]
      ),
      size = point_size
    ) +

    ggplot2::theme_void() +

    ggplot2::labs(
      title = title,
      colour = NULL
      # caption = legend_text
    ) +

    ggplot2::theme(
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(
        hjust = 0.5
      ),
      plot.margin = ggplot2::margin(20, 20, 20, 20),
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = 8,
        margin = ggplot2::margin(
          t = 10
        )
      )
    )

  if (isTRUE(show_field_numbers)) {
    p <- p +
      ggplot2::geom_text(
        data = framework$field_labels,
        ggplot2::aes(
          x,
          y,
          label = label
        ),
        size = 3,
        colour = "grey40",
        inherit.aes = FALSE
      )
  }

  if (isTRUE(show_percentage_labels)) {
    p <- .add_durov_percentage_labels(
      plot = p,
      grid_interval = grid_interval,
      size = percentage_label_size
    )
  }

  p <- .add_durov_square_labels(p)

  p +
    ggplot2::coord_equal(
      xlim = c(0, 215),
      ylim = c(-15, 200),
      expand = FALSE,
      clip = "off"
    ) +
    .theme_durov() +
    ggplot2::labs(
      title = title,
      colour = NULL
    ) +
    .scale_color_env()
}

#' Durov Diagram Framework
#'
#' Generates the cation triangle, anion triangle,
#' central projection square, and nine-field grid.
#'
#' @noRd
.durov_framework <- function() {
  h <- 50 * sqrt(3)

  square_x <- 100
  square_y <- 0

  square_size <- 100

  cation_triangle <- tibble::tibble(
    x = c(
      100,
      100,
      100 - h,
      100
    ),
    y = c(
      0,
      100,
      50,
      0
    )
  )

  anion_triangle <- tibble::tibble(
    x = c(
      100,
      200,
      150,
      100
    ),
    y = c(
      100,
      100,
      100 + h,
      100
    )
  )

  square <- tibble::tibble(
    x = c(
      100,
      200,
      200,
      100,
      100
    ),
    y = c(
      0,
      0,
      100,
      100,
      0
    )
  )

  grid_values <- c(
    100 / 3,
    200 / 3
  )

  square_grid_v <- tibble::tibble(
    x = square_x + grid_values,
    xend = square_x + grid_values,
    y = square_y,
    yend = square_y + square_size
  )

  square_grid_h <- tibble::tibble(
    x = square_x,
    xend = square_x + square_size,
    y = square_y + grid_values,
    yend = square_y + grid_values
  )

  field_labels <- tidyr::expand_grid(
    row = 1:3,
    col = 1:3
  ) |>
    dplyr::mutate(
      label = as.character(
        (row - 1L) * 3L + col
      ),
      x = 100 +
        (col - 0.5) * 100 / 3,
      y = 100 -
        (row - 0.5) * 100 / 3
    )

  list(
    cation_triangle = cation_triangle,
    anion_triangle = anion_triangle,
    square = square,
    square_grid_v = square_grid_v,
    square_grid_h = square_grid_h,
    field_labels = field_labels
  )
}

#' Generate Durov Percentage Labels
#'
#' Generates percentage labels along the exposed edges
#' of the cation and anion triangles.
#'
#' @param interval Percentage interval.
#' @param offset Perpendicular label offset.
#'
#' @return Tibble containing label coordinates.
#'
#' @noRd
.durov_percentage_labels <- function(
  interval = 20,
  offset = 6
) {
  geometry <- .durov_geometry_spec()

  if (
    !is.numeric(interval) ||
      length(interval) != 1L ||
      !is.finite(interval) ||
      interval <= 0 ||
      interval >= 100
  ) {
    rlang::abort(
      "`interval` must be between 0 and 100."
    )
  }

  if (
    !is.numeric(offset) ||
      length(offset) != 1L ||
      !is.finite(offset) ||
      offset < 0
  ) {
    rlang::abort(
      "`offset` must be finite and non-negative."
    )
  }

  h <- geometry$triangle_height
  s <- geometry$square_size
  x0 <- geometry$square_xmin
  y0 <- geometry$square_ymin
  y1 <- geometry$square_ymax

  edges <- tibble::tribble(
    ~diagram       , ~axis         , ~x1        , ~y1        , ~x2   , ~y2 ,
    ~reverse_label ,

    "cation"       , "calcium"     ,
    x0             , y0            , x0 - h     , y0 + s / 2 , TRUE  ,

    "cation"       , "magnesium"   ,
    x0 - h         , y0 + s / 2    , x0         , y1         , FALSE ,

    "anion"        , "bicarbonate" ,
    x0             , y1            , x0 + s / 2 , y1 + h     , TRUE  ,

    "anion"        , "sulfate"     ,
    x0 + s / 2     , y1 + h        , x0 + s     , y1         , FALSE
  )

  values <- seq(
    interval,
    100 - interval,
    by = interval
  )

  purrr::pmap_dfr(
    edges,
    function(
      diagram,
      axis,
      x1,
      y1,
      x2,
      y2,
      reverse_label
    ) {
      q <- values / 100

      x <- x1 + q * (x2 - x1)
      y <- y1 + q * (y2 - y1)

      center <- switch(
        diagram,
        cation = c(
          x0 - h / 3,
          y0 + s / 2
        ),
        anion = c(
          x0 + s / 2,
          y1 + h / 3
        )
      )

      coords <- .offset_piper_label(
        x = x,
        y = y,
        dx = x2 - x1,
        dy = y2 - y1,
        center_x = center[1],
        center_y = center[2],
        distance = offset
      )

      tibble::tibble(
        diagram = diagram,
        axis = axis,
        percentage = values,
        label = paste0(
          if (reverse_label) {
            100 - values
          } else {
            values
          },
          "%"
        ),
        x = coords$x,
        y = coords$y
      )
    }
  )
}

#' Add Durov Square Axis Labels
#'
#' @noRd
.add_durov_square_labels <- function(plot) {
  geometry <- .durov_geometry_spec()

  xmid <- (geometry$square_xmin +
    geometry$square_xmax) /
    2

  ymid <- (geometry$square_ymin +
    geometry$square_ymax) /
    2

  plot +
    ggplot2::annotate(
      "text",
      x = xmid,
      y = geometry$square_ymin - 12,
      label = "Anion ternary projection (%)",
      size = 3
    ) +
    ggplot2::annotate(
      "text",
      x = geometry$square_xmax + 12,
      y = ymid,
      label = "Cation ternary projection (%)",
      angle = 90,
      size = 3
    )
}

#' Add Durov Percentage Labels
#'
#' @noRd
.add_durov_percentage_labels <- function(
  plot,
  grid_interval = 20,
  size = 2.5
) {
  labels <- .durov_percentage_labels(
    interval = grid_interval
  )

  plot +
    ggplot2::geom_text(
      data = labels,
      ggplot2::aes(
        x = x,
        y = y,
        label = label
      ),
      inherit.aes = FALSE,
      size = size,
      colour = "grey40",
      show.legend = FALSE
    )
}

#' Generate Durov Composition Links
#'
#' Creates line segments connecting each sample's
#' ternary compositions to its central-square position.
#'
#' These are visual composition links, not conventional
#' perpendicular Durov projection lines.
#'
#' @param df Durov coordinate data.
#'
#' @return Tibble containing line-segment coordinates.
#'
#' @noRd
.durov_projection_lines <- function(df) {
  required <- c(
    "cation_x",
    "cation_y",
    "anion_x",
    "anion_y",
    "durov_x_plot",
    "durov_y_plot"
  )

  .validate_required_cols(df, required)

  df <- df[
    stats::complete.cases(df[, required]),
    ,
    drop = FALSE
  ]

  dplyr::bind_rows(
    tibble::tibble(
      component = "cation",
      x = df$cation_x,
      y = df$cation_y,
      xend = df$durov_x_plot,
      yend = df$cation_y
    ),
    tibble::tibble(
      component = "anion",
      x = df$anion_x,
      y = df$anion_y,
      xend = df$anion_x,
      yend = df$durov_y_plot
    )
  )
}

#' Durov Diagram Theme
#'
#' @noRd
.theme_durov <- function(
  base_size = 11
) {
  ggplot2::theme_void(
    base_size = base_size
  ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        hjust = 0.5,
        face = "bold",
        size = base_size + 3
      ),
      legend.position = "right",
      legend.title = ggplot2::element_text(
        face = "bold"
      ),
      legend.key = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(
        15,
        25,
        15,
        25
      )
    )
}

#' Durov field legend
#'
#' @noRd
.durov_field_legend <- function() {
  tibble::tribble(
    ~field , ~interpretation ,

         1 , ""              ,
         2 , ""              ,
         3 , ""              ,

         4 , ""              ,
         5 , ""              ,
         6 , ""              ,

         7 , ""              ,
         8 , ""              ,
         9 , ""
  )
}

#' Add standards to plot
#'
#' @param plot ggplot object.
#' @param df Plotting dataframe.
#' @param standards Logical.
#'
#' @noRd

.add_standards <- function(
  plot,
  df,
  standards = TRUE
) {
  if (!isTRUE(standards)) {
    return(plot)
  }

  std_df <- .prepare_standards_data(df)

  if (nrow(std_df) == 0) {
    return(plot)
  }

  plot +
    ggplot2::geom_hline(
      data = std_df,
      ggplot2::aes(
        yintercept = .standard_value,
        linetype = .standard_type
      ),
      color = "red",
      linewidth = 0.9,
      inherit.aes = FALSE,
      show.legend = TRUE
    ) +
    ggplot2::scale_linetype_discrete(
      name = "Standard"
    )
}

#' Animate plots by date
#' @export
.add_animation <- function(
  plot,
  state_var,
  state_length = 1,
  transition_length = 1
) {
  plot +

    gganimate::transition_states(
      states = !!rlang::sym(
        state_var
      ),

      state_length = state_length,

      transition_length = transition_length,

      wrap = FALSE
    ) +

    gganimate::ease_aes(
      "cubic-in-out"
    )
}


#' Save animated plots to HTML
#' @export
save_animation <- function(
  animation,
  filename,
  fps = 2,
  width = 1200,
  height = 800
) {
  if (!requireNamespace(c("gganimate", "gifski"), quietly = TRUE)) {
    stop(
      "Packages 'gganimate' and 'gifski' are required for animation.",
      call. = FALSE
    )
  }
  gganimate::anim_save(
    filename,
    animation = animation,
    fps = fps,
    width = width,
    height = height,
    renderer = gifski::gifski_renderer()
  )
}

#' Spatial Plot
#' @export
sp_plot <- function(
  df,
  x = "analysis_result",
  color = "location_id",
  sample_interval = "semi-annually",
  group_var = "param_name",
  facet_var = "sample_date"
) {
  df |>
    group_by_(group_var) |>
    do(
      plot = .sp_plot(
        .,
        x = x,
        color = color,
        sample_interval = sample_interval,
        group_var = group_var,
        facet_var = facet_var
      )
    )
}

#' Helper function for sp_plot
#'
#' @noRd
.sp_plot <- function(
  df,
  x = "analysis_result",
  color = "location_id",
  sample_interval = "semi-annually",
  group_var = NULL,
  facet_var = NULL
) {
  if (sample_interval == "semi-annually") {
    df$sample_date <- lubridate::semester(df$sample_date, with_year = TRUE)
  }

  if (sample_interval == "quarterly") {
    df$sample_date <- lubridate::quarter(df$sample_date, with_year = TRUE)
  }

  p <- ggplot(data = df, aes_string(size = x, color = color)) +
    geom_sf() +
    theme_bw() +
    theme(plot.title = element_text(hjust = 0.5)) +
    scale_size_continuous(name = "Analysis Result") +
    scale_color_viridis_d("Location ID")

  if (!is.null(facet_var)) {
    p <- p +
      facet_wrap(paste(facet_var)) +
      ggtitle(paste("Plot for", df[[paste(group_var)]][1], "\n", sep = " "))
  }

  print(p)
}
