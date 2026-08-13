#' Automatic univariate EDA
#'
#' Chooses an appropriate plot for every column: histogram + density for
#' numeric variables, bar plot for categorical variables. Uses \pkg{ggplot2}
#' when installed, and falls back to base graphics otherwise, so the
#' function never fails purely for lack of a suggested plotting package.
#'
#' @param data data.frame
#' @param vars optional character vector of columns to plot (default: all)
#' @param max_vars safety cap on number of plots produced in one call
#' @return invisibly, a list of the plot objects (ggplot objects if
#'   \pkg{ggplot2} is available, otherwise NULL, since base plots draw
#'   directly to the graphics device)
#' @export
eda_univariate <- function(data, vars = NULL, max_vars = 12) {
  stopifnot(is.data.frame(data))
  vars <- vars %||% names(data)
  vars <- utils::head(vars, max_vars)
  types <- .column_types(data)[vars]
  use_gg <- .has_pkg("ggplot2")
  plots <- list()

  for (v in vars) {
    x <- data[[v]]
    if (types[[v]] == "numeric") {
      if (use_gg) {
        gg <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[v]])) +
          ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density)),
                                   bins = 30, fill = "#c8a84b", alpha = .7) +
          ggplot2::geom_density(colour = "#1a3a2a", linewidth = 1) +
          ggplot2::labs(title = paste("Distribution of", v), x = v, y = "Density") +
          theme_awe()
        plots[[v]] <- gg
      } else {
        graphics::hist(x, main = paste("Distribution of", v), xlab = v,
                        col = "#c8a84b", border = "white", freq = FALSE)
        graphics::lines(stats::density(stats::na.omit(x)), col = "#1a3a2a", lwd = 2)
        plots[[v]] <- NULL
      }
    } else {
      tab <- sort(table(x), decreasing = TRUE)
      if (use_gg) {
        df <- data.frame(level = names(tab), count = as.numeric(tab))
        df$level <- factor(df$level, levels = df$level)
        gg <- ggplot2::ggplot(df, ggplot2::aes(x = level, y = count)) +
          ggplot2::geom_col(fill = "#1a3a2a") +
          ggplot2::labs(title = paste("Distribution of", v), x = v, y = "Count") +
          theme_awe() +
          ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
        plots[[v]] <- gg
      } else {
        graphics::barplot(tab, main = paste("Distribution of", v),
                           col = "#1a3a2a", border = NA, las = 2)
        plots[[v]] <- NULL
      }
    }
  }
  invisible(plots)
}

#' Combined multi-panel EDA overview
#'
#' Arranges \code{\link{eda_univariate}} plots for several variables into a
#' single multi-panel figure using \pkg{patchwork} (or \pkg{gridExtra} as a
#' fallback) when \pkg{ggplot2} is available, for a quick visual overview of
#' a data set's distributions in one call.
#'
#' @param data data.frame
#' @param vars optional character vector of columns to plot (default: all)
#' @param max_vars safety cap on number of panels
#' @param ncol number of columns in the panel grid
#' @return the combined plot object (invisibly, if only base graphics are
#'   available, in which case panels are drawn directly via \code{par(mfrow)})
#' @export
eda_report <- function(data, vars = NULL, max_vars = 9, ncol = 3) {
  stopifnot(is.data.frame(data))
  vars <- vars %||% names(data)
  vars <- utils::head(vars, max_vars)

  if (.has_pkg("ggplot2") && (.has_pkg("patchwork") || .has_pkg("gridExtra"))) {
    plots <- eda_univariate(data, vars = vars, max_vars = max_vars)
    plots <- plots[!vapply(plots, is.null, logical(1))]
    if (length(plots) == 0) stop("No plottable variables found.")
    if (.has_pkg("patchwork")) {
      combined <- Reduce(`+`, plots) + patchwork::plot_layout(ncol = ncol) +
        patchwork::plot_annotation(title = "Exploratory Data Overview")
      return(combined)
    }
    return(gridExtra::grid.arrange(grobs = plots, ncol = ncol, top = "Exploratory Data Overview"))
  }

  op <- graphics::par(mfrow = c(ceiling(length(vars) / ncol), ncol))
  on.exit(graphics::par(op))
  invisible(eda_univariate(data, vars = vars, max_vars = max_vars))
}

#' Automatic bivariate EDA against a target variable
#'
#' Detects the type of each predictor and the target and chooses an
#' appropriate paired plot: scatter (numeric x numeric), boxplot
#' (numeric x categorical), or a mosaic-style proportion bar chart
#' (categorical x categorical).
#'
#' @param data data.frame
#' @param target character, name of the target column
#' @param vars optional character vector of predictors (default: all others)
#' @param max_vars safety cap on the number of plots produced
#' @export
eda_bivariate <- function(data, target, vars = NULL, max_vars = 12) {
  stopifnot(is.data.frame(data), target %in% names(data))
  vars <- vars %||% setdiff(names(data), target)
  vars <- utils::head(vars, max_vars)
  types <- .column_types(data)
  target_type <- types[[target]]
  use_gg <- .has_pkg("ggplot2")
  plots <- list()

  for (v in vars) {
    vtype <- types[[v]]
    if (vtype == "numeric" && target_type == "numeric") {
      if (use_gg) {
        gg <- ggplot2::ggplot(data, ggplot2::aes(x = .data[[v]], y = .data[[target]])) +
          ggplot2::geom_point(colour = "#1a3a2a", alpha = .6) +
          ggplot2::geom_smooth(method = "loess", colour = "#c8a84b", se = FALSE) +
          ggplot2::labs(title = paste(target, "vs", v)) + theme_awe()
        plots[[v]] <- gg
      } else {
        graphics::plot(data[[v]], data[[target]], xlab = v, ylab = target,
                        main = paste(target, "vs", v), pch = 19, col = "#1a3a2a")
        graphics::lines(stats::lowess(data[[v]], data[[target]]), col = "#c8a84b", lwd = 2)
      }
    } else if (vtype == "numeric" && target_type != "numeric") {
      if (use_gg) {
        gg <- ggplot2::ggplot(data, ggplot2::aes(x = factor(.data[[target]]), y = .data[[v]])) +
          ggplot2::geom_boxplot(fill = "#c8a84b") +
          ggplot2::labs(title = paste(v, "by", target), x = target) +
          theme_awe()
        plots[[v]] <- gg
      } else {
        graphics::boxplot(data[[v]] ~ data[[target]], xlab = target, ylab = v,
                           main = paste(v, "by", target), col = "#c8a84b")
      }
    } else if (vtype != "numeric" && target_type == "numeric") {
      if (use_gg) {
        gg <- ggplot2::ggplot(data, ggplot2::aes(x = factor(.data[[v]]), y = .data[[target]])) +
          ggplot2::geom_boxplot(fill = "#1a3a2a", colour = "#1a3a2a", alpha = .7) +
          ggplot2::labs(title = paste(target, "by", v), x = v) + theme_awe()
        plots[[v]] <- gg
      } else {
        graphics::boxplot(data[[target]] ~ data[[v]], xlab = v, ylab = target,
                           main = paste(target, "by", v), col = "#1a3a2a")
      }
    } else {
      tab <- table(data[[v]], data[[target]])
      prop <- prop.table(tab, margin = 1)
      if (use_gg) {
        df <- as.data.frame(prop)
        names(df) <- c(v, target, "proportion")
        gg <- ggplot2::ggplot(df, ggplot2::aes(x = .data[[v]], y = proportion, fill = .data[[target]])) +
          ggplot2::geom_col(position = "fill") +
          ggplot2::scale_fill_manual(values = awe_palette(nlevels(factor(df[[target]])))) +
          ggplot2::labs(title = paste(target, "by", v), y = "Proportion") +
          theme_awe() +
          ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
        plots[[v]] <- gg
      } else {
        graphics::barplot(t(prop), beside = FALSE, legend.text = TRUE,
                           main = paste(target, "by", v), col = awe_palette(nrow(t(prop))),
                           las = 2)
      }
    }
  }
  invisible(plots)
}
