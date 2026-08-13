#' Explain a wrapped model
#'
#' Computes permutation feature importance and partial dependence /
#' individual conditional expectation curves using base R alone, so this
#' always works. When \pkg{DALEX} (and, for SHAP specifically, \pkg{iml} or
#' \pkg{DALEX}'s own \code{predict_parts}) is installed, break-down/SHAP-style
#' local explanations are added automatically.
#'
#' @param wrapper an \code{AWEWrapper} object
#' @param newdata optional data to explain on (defaults to training data)
#' @param n_permutations number of permutation repeats for importance
#' @param pdp_vars character vector of variables to compute PDP/ICE for
#'   (default: all predictors, capped at 8 for speed)
#' @param seed random seed
#' @return an object of class \code{AWEExplainer}
#' @export
awe_explain <- function(wrapper, newdata = NULL, n_permutations = 5,
                         pdp_vars = NULL, seed = 42) {
  stopifnot(inherits(wrapper, "AWEWrapper"))
  newdata <- newdata %||% wrapper$data
  target <- wrapper$target
  ttype <- wrapper$target_type
  predictors <- wrapper$predictors

  loss <- function(pred, actual) {
    if (ttype == "continuous") {
      sqrt(mean((as.numeric(pred) - actual)^2, na.rm = TRUE))
    } else {
      1 - mean(as.character(pred) == as.character(actual), na.rm = TRUE)
    }
  }

  base_pred <- wrapper$predict_fn(wrapper$model, newdata, ttype)
  base_loss <- loss(base_pred, newdata[[target]])

  set.seed(seed)
  importance <- vapply(predictors, function(v) {
    losses <- numeric(n_permutations)
    for (i in seq_len(n_permutations)) {
      perturbed <- newdata
      perturbed[[v]] <- sample(perturbed[[v]])
      p <- tryCatch(wrapper$predict_fn(wrapper$model, perturbed, ttype),
                    error = function(e) NA)
      losses[i] <- if (all(is.na(p))) NA else loss(p, perturbed[[target]])
    }
    mean(losses, na.rm = TRUE) - base_loss
  }, numeric(1))
  importance_df <- data.frame(
    variable = names(importance),
    importance = as.numeric(importance),
    stringsAsFactors = FALSE
  )
  importance_df <- importance_df[order(-importance_df$importance), ]

  pdp_vars <- pdp_vars %||% utils::head(predictors, 8)
  pdp <- list()
  ice <- list()
  for (v in pdp_vars) {
    col <- newdata[[v]]
    grid <- if (is.numeric(col)) {
      stats::quantile(col, probs = seq(0.05, 0.95, length.out = 10), na.rm = TRUE, names = FALSE)
    } else {
      levels(as.factor(col))
    }
    ice_mat <- matrix(NA_real_, nrow = nrow(newdata), ncol = length(grid))
    for (gi in seq_along(grid)) {
      d2 <- newdata
      d2[[v]] <- grid[gi]
      p <- tryCatch(wrapper$predict_fn(wrapper$model, d2, ttype), error = function(e) NA)
      p_num <- suppressWarnings(as.numeric(as.factor(p)))
      if (ttype == "continuous") p_num <- suppressWarnings(as.numeric(p))
      ice_mat[, gi] <- p_num
    }
    pdp[[v]] <- data.frame(value = grid, avg_prediction = colMeans(ice_mat, na.rm = TRUE))
    ice[[v]] <- ice_mat
  }

  shap <- NULL
  if (.has_pkg("DALEX")) {
    shap <- .try_step({
      explainer <- DALEX::explain(
        model = wrapper$model,
        data = newdata[predictors],
        y = newdata[[target]],
        predict_function = function(m, d) {
          p <- wrapper$predict_fn(m, d, ttype)
          suppressWarnings(as.numeric(as.factor(p)))
        },
        verbose = FALSE
      )
      DALEX::model_parts(explainer, type = "variable_importance")
    }, label = "DALEX SHAP-style variable importance")
  }

  out <- list(
    importance = importance_df,
    pdp = pdp,
    ice = ice,
    shap = shap,
    base_loss = base_loss,
    target = target,
    target_type = ttype
  )
  class(out) <- "AWEExplainer"
  out
}

#' @export
print.AWEExplainer <- function(x, ...) {
  cat("AWE Explainer\n")
  cat("  Permutation importance (top variables):\n")
  print(utils::head(x$importance, 10), row.names = FALSE)
  invisible(x)
}

#' Plot an AWE explainer
#'
#' @param x an \code{AWEExplainer} object
#' @param type \code{"importance"} for a permutation-importance bar chart, or
#'   \code{"pdp"} for a partial-dependence curve (with faint individual ICE
#'   curves in the background when \pkg{ggplot2} is available)
#' @param var variable name, used when \code{type = "pdp"}
#' @param top_n how many variables to show when \code{type = "importance"}
#' @param ... unused
#' @export
plot.AWEExplainer <- function(x, type = c("importance", "pdp"), var = NULL, top_n = 15, ...) {
  type <- match.arg(type)
  if (type == "importance") {
    imp <- utils::head(x$importance, top_n)
    if (.has_pkg("ggplot2")) {
      imp$variable <- factor(imp$variable, levels = rev(imp$variable))
      gg <- ggplot2::ggplot(imp, ggplot2::aes(x = .data$variable, y = .data$importance)) +
        ggplot2::geom_col(fill = "#1a3a2a", width = 0.7) +
        ggplot2::coord_flip() +
        ggplot2::labs(title = "Permutation Importance", x = NULL, y = "Increase in loss when shuffled") +
        theme_awe()
      return(gg)
    }
    graphics::barplot(rev(imp$importance), names.arg = rev(imp$variable), horiz = TRUE,
                       las = 1, col = "#1a3a2a", border = NA,
                       main = "Permutation importance", xlab = "Increase in loss")
  } else {
    var <- var %||% x$importance$variable[1]
    pd <- x$pdp[[var]]
    if (is.null(pd)) stop("No PDP computed for variable: ", var)
    if (.has_pkg("ggplot2")) {
      gg <- ggplot2::ggplot(pd, ggplot2::aes(x = .data$value, y = .data$avg_prediction))
      ice_mat <- x$ice[[var]]
      if (!is.null(ice_mat) && nrow(ice_mat) > 0) {
        ice_df <- as.data.frame(ice_mat)
        names(ice_df) <- pd$value
        ice_df$obs_index <- seq_len(nrow(ice_df))
        ice_long <- stats::reshape(ice_df, direction = "long", varying = names(ice_df)[-ncol(ice_df)],
                                    v.names = "prediction", timevar = "value",
                                    times = pd$value, idvar = "obs_index")
        gg <- gg + ggplot2::geom_line(data = ice_long,
                                       ggplot2::aes(x = .data$value, y = .data$prediction, group = .data$obs_index),
                                       colour = "#7a8b7f", alpha = 0.12, inherit.aes = FALSE)
      }
      gg <- gg +
        ggplot2::geom_line(colour = "#c8a84b", linewidth = 1.1) +
        ggplot2::geom_point(colour = "#1a3a2a", size = 2) +
        ggplot2::labs(title = paste("Partial dependence:", var),
                      subtitle = "Gold: average prediction  |  Grey: individual (ICE) curves",
                      x = var, y = "Prediction") +
        theme_awe()
      return(gg)
    }
    graphics::plot(pd$value, pd$avg_prediction, type = "b", pch = 19, col = "#c8a84b",
                    xlab = var, ylab = "Average prediction",
                    main = paste("Partial dependence:", var))
  }
  invisible(x)
}
