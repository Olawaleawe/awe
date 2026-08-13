#' Analyze, Wrap, Explain: the end-to-end AWE pipeline
#'
#' A single call runs a data set through the whole analytical workflow:
#' explore -> preprocess -> select features -> model -> wrap -> explain ->
#' evaluate -> story. Each stage is also exported on its own
#' (\code{awe_explore()}, \code{awe_preprocess()}, \code{awe_select_features()},
#' \code{awe_model()}, \code{awe_wrap()}, \code{awe_explain()},
#' \code{awe_evaluate()}, \code{awe_story()}) for users who want to run or
#' customise individual steps -- in the same spirit as \pkg{caret}'s
#' \code{train()}, but covering the whole workflow rather than just fitting.
#'
#' @param data data.frame
#' @param target character, name of the target/outcome column
#' @param k number of cross-validation folds used for model selection
#' @param test_prop proportion of data held out for evaluation
#' @param stratify logical, whether the train/test split should be
#'   stratified by the target (see \code{\link{awe_preprocess}})
#' @param select_features logical, whether to run automatic feature
#'   selection (near-zero-variance + correlation filters, see
#'   \code{\link{awe_select_features}}) before modelling
#' @param top_n_features optional integer cap on the number of predictors
#'   kept by feature selection (by univariate association with the target);
#'   \code{NULL} keeps everything that survives the nzv/correlation filters
#' @param models optional character vector restricting which model
#'   candidates to try (see \code{\link{awe_model}}); \code{NULL} tries all
#'   available for the detected target type
#' @param explain logical, whether to compute explanations (can be slow on
#'   large data; set to FALSE to skip)
#' @param seed random seed used throughout for reproducibility
#' @return an object of class \code{awe}, a list with elements
#'   \code{explore}, \code{preprocess}, \code{feature_selection},
#'   \code{model}, \code{wrapper}, \code{explainer}, \code{evaluation}, and
#'   \code{story}
#' @export
#' @examples
#' fit <- awe(mtcars, target = "mpg", k = 3)
#' print(fit)
#' summary(fit)
awe <- function(data, target, k = 5, test_prop = 0.25, stratify = TRUE,
                 select_features = FALSE, top_n_features = NULL, models = NULL,
                 explain = TRUE, seed = 42) {
  stopifnot(is.data.frame(data), target %in% names(data))

  .section("1/7 Explore")
  exploration <- awe_explore(data, target = target)
  print(exploration)

  .section("2/7 Preprocess")
  split <- awe_preprocess(data, target = target, test_prop = test_prop,
                           stratify = stratify, seed = seed)
  if (length(split$dropped_vars) > 0) {
    cat("  Dropped zero-variance/degenerate variables:", paste(split$dropped_vars, collapse = ", "), "\n")
  }
  cat(sprintf("  Train: %d rows | Test: %d rows\n", nrow(split$train), nrow(split$test)))

  .section("3/7 Select features")
  feature_selection <- NULL
  if (isTRUE(select_features)) {
    feature_selection <- .try_step(
      awe_select_features(split$train, target = target, top_n = top_n_features),
      label = "feature selection"
    )
    if (!is.null(feature_selection)) {
      print(feature_selection)
      split$train <- split$train[, c(feature_selection$selected, target), drop = FALSE]
      split$test <- split$test[, c(feature_selection$selected, target), drop = FALSE]
    }
  } else {
    cat("  Skipped (select_features = FALSE)\n")
  }

  .section("4/7 Model")
  model_result <- awe_model(split$train, target = target, k = k, models = models, seed = seed)
  print(model_result)

  .section("5/7 Wrap")
  wrapper <- awe_wrap(model_result)
  print(wrapper)

  .section("6/7 Explain")
  explainer <- NULL
  if (isTRUE(explain)) {
    explainer <- .try_step(awe_explain(wrapper, newdata = split$train, seed = seed),
                            label = "explainability")
    if (!is.null(explainer)) print(explainer)
  } else {
    cat("  Skipped (explain = FALSE)\n")
  }

  .section("7/7 Evaluate")
  evaluation <- .try_step(awe_evaluate(wrapper, newdata = split$test), label = "evaluation")
  if (!is.null(evaluation)) print(evaluation)

  out <- list(
    data = data, target = target,
    explore = exploration, preprocess = split, feature_selection = feature_selection,
    model = model_result, wrapper = wrapper,
    explainer = explainer, evaluation = evaluation
  )
  class(out) <- "awe"
  out$story <- .try_step(awe_story(out), label = "storytelling")
  out
}

#' @export
print.awe <- function(x, ...) {
  cat("<awe analysis>\n")
  cat(sprintf("  Target: %s (%s)\n", x$target, x$model$target_type))
  cat(sprintf("  Candidates tried: %d | Best model: %s\n",
              length(x$model$candidates_fitted), x$model$best_name))
  if (!is.null(x$evaluation)) {
    if (x$evaluation$target_type == "continuous") {
      cat(sprintf("  Test RMSE: %.4f | Test R2: %.4f\n", x$evaluation$metrics$RMSE, x$evaluation$metrics$R2))
    } else {
      cat(sprintf("  Test Accuracy: %.4f\n", x$evaluation$metrics$accuracy))
    }
  }
  cat("Use summary(), plot(), varImp(), explain(), or report() for more detail.\n")
  invisible(x)
}

#' @export
summary.awe <- function(object, ...) {
  cat("========== AWE Analysis Summary ==========\n")
  print(object$explore)
  cat("\n")
  if (!is.null(object$feature_selection)) { print(object$feature_selection); cat("\n") }
  print(object$model)
  if (!is.null(object$evaluation)) { cat("\n"); print(object$evaluation) }
  if (!is.null(object$story)) { cat("\n"); print(object$story) }
  invisible(object)
}

#' Plot an AWE analysis
#'
#' @param x an \code{awe} object
#' @param type one of \code{"importance"} (permutation importance),
#'   \code{"pdp"} (partial dependence for one variable, see \code{var}),
#'   \code{"leaderboard"} (cross-validated model comparison),
#'   \code{"tree"} (visualise a decision-tree candidate, see \code{which}),
#'   \code{"roc"} (ROC curve, binary targets only),
#'   \code{"confusion"} (confusion-matrix heatmap, classification only), or
#'   \code{"residuals"} (residual diagnostics, continuous targets only)
#' @param var variable name, used when \code{type = "pdp"}
#' @param which candidate model name, used when \code{type = "tree"}
#'   (default \code{"decision_tree"})
#' @param ... passed on to the underlying plot method
#' @export
plot.awe <- function(x, type = c("importance", "pdp", "leaderboard", "tree",
                                  "roc", "confusion", "residuals"),
                      var = NULL, which = "decision_tree", ...) {
  type <- match.arg(type)
  if (type == "leaderboard") return(plot_leaderboard(x$model))
  if (type == "tree") return(plot_tree(x$model, which = which))
  if (type == "roc") return(plot_roc(x$wrapper, ...))
  if (type == "confusion") {
    if (is.null(x$evaluation)) stop("No evaluation available; re-run awe() first.")
    return(plot_confusion(x$evaluation))
  }
  if (type == "residuals") return(plot_residuals(x$wrapper, ...))
  if (is.null(x$explainer)) stop("No explainer available; re-run awe() with explain = TRUE.")
  plot(x$explainer, type = type, var = var, ...)
}

#' @export
predict.awe <- function(object, newdata = NULL, ...) {
  predict(object$wrapper, newdata = newdata, ...)
}

#' Explain generic
#' @param x object to explain
#' @param ... additional arguments passed to methods
#' @export
explain <- function(x, ...) UseMethod("explain")

#' @export
explain.awe <- function(x, ...) {
  if (is.null(x$explainer)) awe_explain(x$wrapper, ...) else x$explainer
}

#' Report generic
#' @param x object to report on
#' @param ... additional arguments passed to methods
#' @export
report <- function(x, ...) UseMethod("report")

#' @export
report.awe <- function(x, ...) awe_report(x, ...)
