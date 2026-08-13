#' Correlation heatmap
#'
#' @param data data.frame
#' @param vars optional character vector of numeric columns (default: all
#'   numeric columns)
#' @export
plot_correlation <- function(data, vars = NULL) {
  stopifnot(is.data.frame(data))
  vars <- vars %||% names(data)[.column_types(data) == "numeric"]
  vars <- vars[vars %in% names(data)]
  if (length(vars) < 2) stop("Need at least two numeric variables to plot a correlation heatmap.")
  cm <- stats::cor(data[vars], use = "pairwise.complete.obs")

  if (.has_pkg("ggplot2")) {
    df <- as.data.frame(as.table(cm))
    names(df) <- c("Var1", "Var2", "Correlation")
    gg <- ggplot2::ggplot(df, ggplot2::aes(x = .data$Var1, y = .data$Var2, fill = .data$Correlation)) +
      ggplot2::geom_tile(colour = "white", linewidth = 0.6) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", .data$Correlation)), size = 3, colour = "#1a3a2a") +
      ggplot2::scale_fill_gradient2(low = "#c8a84b", mid = "white", high = "#1a3a2a", midpoint = 0, limits = c(-1, 1)) +
      ggplot2::labs(title = "Correlation Heatmap", x = NULL, y = NULL) +
      theme_awe() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1), panel.grid = ggplot2::element_blank())
    return(gg)
  }

  if (.has_pkg("corrplot")) {
    corrplot::corrplot(cm, method = "color", col = grDevices::colorRampPalette(c("#c8a84b", "white", "#1a3a2a"))(200),
                        addCoef.col = "grey30", number.cex = 0.7, tl.col = "#1a3a2a", tl.srt = 45,
                        title = "Correlation Heatmap", mar = c(0, 0, 2, 0))
    return(invisible(cm))
  }

  n <- ncol(cm)
  graphics::image(1:n, 1:n, cm[, n:1], axes = FALSE, xlab = "", ylab = "",
                   col = grDevices::colorRampPalette(c("#c8a84b", "white", "#1a3a2a"))(100),
                   main = "Correlation Heatmap")
  graphics::axis(1, at = 1:n, labels = colnames(cm), las = 2, cex.axis = 0.7)
  graphics::axis(2, at = 1:n, labels = rev(colnames(cm)), las = 2, cex.axis = 0.7)
  invisible(cm)
}

#' Missing-value overview plot
#'
#' @param data data.frame
#' @export
plot_missingness <- function(data) {
  stopifnot(is.data.frame(data))
  pct <- vapply(data, function(col) 100 * sum(is.na(col)) / length(col), numeric(1))
  df <- data.frame(variable = names(pct), pct_missing = as.numeric(pct))
  df <- df[order(-df$pct_missing), ]

  if (.has_pkg("ggplot2")) {
    df$variable <- factor(df$variable, levels = rev(df$variable))
    gg <- ggplot2::ggplot(df, ggplot2::aes(x = .data$variable, y = .data$pct_missing)) +
      ggplot2::geom_col(fill = ifelse(df$pct_missing > 0, "#c8a84b", "#1a3a2a"), width = 0.7) +
      ggplot2::coord_flip() +
      ggplot2::labs(title = "Missing Values by Variable", x = NULL, y = "% missing") +
      theme_awe()
    return(gg)
  }

  graphics::barplot(rev(df$pct_missing), names.arg = rev(df$variable), horiz = TRUE, las = 1,
                     col = ifelse(rev(df$pct_missing) > 0, "#c8a84b", "#1a3a2a"), border = NA,
                     main = "Missing Values by Variable", xlab = "% missing")
  invisible(df)
}

#' Feature-selection score plot
#'
#' @param fs an \code{AWEFeatureSelection} object (from
#'   \code{awe_select_features()})
#' @param top_n how many top-scoring variables to display
#' @export
plot_feature_selection <- function(fs, top_n = 15) {
  stopifnot(inherits(fs, "AWEFeatureSelection"))
  df <- utils::head(fs$scores, top_n)
  df$selected <- df$variable %in% fs$selected

  if (.has_pkg("ggplot2")) {
    df$variable <- factor(df$variable, levels = rev(df$variable))
    gg <- ggplot2::ggplot(df, ggplot2::aes(x = .data$variable, y = .data$score, fill = .data$selected)) +
      ggplot2::geom_col(width = 0.7) +
      ggplot2::scale_fill_manual(values = c(`TRUE` = "#1a3a2a", `FALSE` = "#c8a84b"), guide = "none") +
      ggplot2::coord_flip() +
      ggplot2::labs(title = "Feature Selection: Univariate Association with Target",
                    x = NULL, y = "Association score") +
      theme_awe()
    return(gg)
  }

  graphics::barplot(rev(df$score), names.arg = rev(df$variable), horiz = TRUE, las = 1,
                     col = ifelse(rev(df$selected), "#1a3a2a", "#c8a84b"), border = NA,
                     main = "Feature Selection Scores", xlab = "Association score")
  invisible(df)
}

#' Model leaderboard comparison plot
#'
#' @param model_result an \code{AWEModel} object
#' @export
plot_leaderboard <- function(model_result) {
  stopifnot(inherits(model_result, "AWEModel"))
  lb <- model_result$leaderboard

  if (.has_pkg("ggplot2")) {
    lb$model <- factor(lb$model, levels = rev(lb$model))
    is_best <- lb$model == model_result$best_name
    gg <- ggplot2::ggplot(lb, ggplot2::aes(x = .data$model, y = .data$mean_score)) +
      ggplot2::geom_col(ggplot2::aes(fill = is_best), width = 0.7, show.legend = FALSE) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$mean_score - .data$sd_score,
                                           ymax = .data$mean_score + .data$sd_score),
                              width = 0.2, colour = "#7a8b7f") +
      ggplot2::scale_fill_manual(values = c(`TRUE` = "#c8a84b", `FALSE` = "#1a3a2a")) +
      ggplot2::coord_flip() +
      ggplot2::labs(title = "Model Comparison (cross-validated)",
                    subtitle = sprintf("Best: %s", model_result$best_name),
                    x = NULL, y = unique(lb$metric)) +
      theme_awe()
    return(gg)
  }

  graphics::barplot(rev(lb$mean_score), names.arg = rev(lb$model), horiz = TRUE, las = 1,
                     col = ifelse(rev(lb$model) == model_result$best_name, "#c8a84b", "#1a3a2a"), border = NA,
                     main = "Model Comparison (cross-validated)", xlab = unique(lb$metric))
  invisible(lb)
}

#' Plot a decision tree from an AWE model
#'
#' Visualises a fitted \code{rpart} tree candidate (\pkg{rpart.plot} if
#' installed, base \code{rpart} plotting otherwise).
#'
#' @param x an \code{AWEModel} or \code{AWEWrapper} object
#' @param which which candidate to plot if \code{x} is an \code{AWEModel}
#'   with multiple candidates (default: \code{"decision_tree"})
#' @export
plot_tree <- function(x, which = "decision_tree") {
  model <- if (inherits(x, "AWEModel")) {
    if (!which %in% names(x$candidates_fitted)) {
      stop("No candidate named '", which, "' was fitted. Available: ",
           paste(names(x$candidates_fitted), collapse = ", "))
    }
    x$candidates_fitted[[which]]
  } else if (inherits(x, "AWEWrapper")) {
    x$model
  } else {
    x
  }
  if (!inherits(model, "rpart")) stop("plot_tree() only supports rpart-based tree models.")

  if (.has_pkg("rpart.plot")) {
    rpart.plot::rpart.plot(model, type = 2, extra = if (model$method == "class") 104 else 101,
                            box.palette = list("#c8a84b", "#1a3a2a"), shadow.col = "gray85",
                            main = "Decision Tree")
  } else {
    graphics::plot(model, uniform = TRUE, margin = 0.1, main = "Decision Tree")
    graphics::text(model, use.n = TRUE, cex = 0.8, col = "#1a3a2a")
  }
  invisible(model)
}

#' ROC curve and AUC for a binary classifier
#'
#' Computes a receiver operating characteristic curve from a fitted
#' \code{AWEWrapper} using its native class probabilities when the engine
#' supplies them (see \code{names(awe_registry("binary"))} for which do),
#' falling back to hard 0/1 predictions otherwise. AUC is computed
#' rank-based (Mann-Whitney U), no extra dependency required.
#'
#' @param wrapper an \code{AWEWrapper} fit on a binary target
#' @param newdata data to evaluate on (default: the wrapper's training data)
#' @param positive the level treated as the positive class (default: the
#'   second factor level)
#' @return invisibly, a list with \code{roc} (data.frame of fpr/tpr) and
#'   \code{auc}; the plot is drawn (or, with \pkg{ggplot2}, returned) as a
#'   side effect
#' @export
plot_roc <- function(wrapper, newdata = NULL, positive = NULL) {
  stopifnot(inherits(wrapper, "AWEWrapper"))
  if (wrapper$target_type != "binary") stop("plot_roc() requires a binary-classification wrapper.")
  newdata <- newdata %||% wrapper$data
  ps <- .positive_class_score(wrapper, newdata, positive)
  actual <- as.character(newdata[[wrapper$target]]) == ps$positive
  auc <- .auc(ps$score, actual)

  thresholds <- sort(unique(c(-Inf, ps$score, Inf)), decreasing = TRUE)
  roc <- do.call(rbind, lapply(thresholds, function(th) {
    pred_pos <- ps$score >= th
    tp <- sum(pred_pos & actual); fp <- sum(pred_pos & !actual)
    fn <- sum(!pred_pos & actual); tn <- sum(!pred_pos & !actual)
    data.frame(fpr = fp / (fp + tn), tpr = tp / (tp + fn))
  }))
  roc <- roc[order(roc$fpr, roc$tpr), ]

  if (.has_pkg("ggplot2")) {
    gg <- ggplot2::ggplot(roc, ggplot2::aes(x = .data$fpr, y = .data$tpr)) +
      ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey70") +
      ggplot2::geom_line(colour = "#1a3a2a", linewidth = 1) +
      ggplot2::geom_area(fill = "#c8a84b", alpha = 0.25) +
      ggplot2::labs(title = "ROC Curve", subtitle = sprintf("AUC = %.3f | positive class: %s", auc, ps$positive),
                    x = "False positive rate", y = "True positive rate") +
      ggplot2::coord_equal() +
      theme_awe()
    print(gg)
  } else {
    graphics::plot(roc$fpr, roc$tpr, type = "l", col = "#1a3a2a", lwd = 2,
                    xlab = "False positive rate", ylab = "True positive rate",
                    main = sprintf("ROC Curve (AUC = %.3f)", auc))
    graphics::abline(0, 1, lty = 2, col = "grey60")
  }
  invisible(list(roc = roc, auc = auc))
}

#' Confusion-matrix heatmap
#'
#' @param evaluation an \code{AWEEvaluation} object (from
#'   \code{\link{awe_evaluate}}) on a classification target
#' @export
plot_confusion <- function(evaluation) {
  stopifnot(inherits(evaluation, "AWEEvaluation"))
  if (is.null(evaluation$confusion)) stop("plot_confusion() requires a classification AWEEvaluation.")
  df <- as.data.frame(evaluation$confusion)

  if (.has_pkg("ggplot2")) {
    gg <- ggplot2::ggplot(df, ggplot2::aes(x = .data$Predicted, y = .data$Actual, fill = .data$Freq)) +
      ggplot2::geom_tile(colour = "white", linewidth = 0.8) +
      ggplot2::geom_text(ggplot2::aes(label = .data$Freq), colour = "white", fontface = "bold") +
      ggplot2::scale_fill_gradient(low = "#7a8b7f", high = "#1a3a2a") +
      ggplot2::labs(title = "Confusion Matrix", x = "Predicted", y = "Actual") +
      theme_awe() +
      ggplot2::theme(legend.position = "none", panel.grid = ggplot2::element_blank())
    return(gg)
  }
  print(evaluation$confusion)
  invisible(evaluation$confusion)
}

#' Regression diagnostic plots: residuals vs fitted, and a normal Q-Q plot
#'
#' @param wrapper an \code{AWEWrapper} fit on a continuous target
#' @param newdata data to evaluate on (default: the wrapper's training data)
#' @export
plot_residuals <- function(wrapper, newdata = NULL) {
  stopifnot(inherits(wrapper, "AWEWrapper"))
  if (wrapper$target_type != "continuous") stop("plot_residuals() requires a continuous-target wrapper.")
  newdata <- newdata %||% wrapper$data
  fitted_val <- as.numeric(wrapper$predict_fn(wrapper$model, newdata, wrapper$target_type))
  actual <- newdata[[wrapper$target]]
  resid_val <- actual - fitted_val

  if (.has_pkg("ggplot2")) {
    df <- data.frame(fitted_val = fitted_val, resid_val = resid_val)
    p1 <- ggplot2::ggplot(df, ggplot2::aes(x = .data$fitted_val, y = .data$resid_val)) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "grey60") +
      ggplot2::geom_point(colour = "#1a3a2a", alpha = 0.65) +
      ggplot2::geom_smooth(method = "loess", se = FALSE, colour = "#c8a84b") +
      ggplot2::labs(title = "Residuals vs Fitted", x = "Fitted value", y = "Residual") +
      theme_awe()

    qq <- as.data.frame(stats::qqnorm(resid_val, plot.it = FALSE))
    names(qq) <- c("theoretical", "sample_q")
    p2 <- ggplot2::ggplot(qq, ggplot2::aes(x = .data$theoretical, y = .data$sample_q)) +
      ggplot2::geom_abline(intercept = mean(resid_val), slope = stats::sd(resid_val),
                            linetype = "dashed", colour = "grey60") +
      ggplot2::geom_point(colour = "#1a3a2a", alpha = 0.65) +
      ggplot2::labs(title = "Normal Q-Q", x = "Theoretical quantiles", y = "Sample quantiles") +
      theme_awe()

    if (.has_pkg("patchwork")) {
      gg <- p1 + p2
      return(gg)
    }
    print(p1)
    return(invisible(p2))
  }

  withr_mfrow <- graphics::par(mfrow = c(1, 2))
  on.exit(graphics::par(withr_mfrow))
  graphics::plot(fitted_val, resid_val, pch = 19, col = "#1a3a2a",
                  xlab = "Fitted value", ylab = "Residual", main = "Residuals vs Fitted")
  graphics::abline(h = 0, lty = 2, col = "grey60")
  stats::qqnorm(resid_val, col = "#1a3a2a", pch = 19, main = "Normal Q-Q")
  stats::qqline(resid_val, col = "#c8a84b", lwd = 2)
  invisible(data.frame(fitted_val = fitted_val, resid_val = resid_val))
}
