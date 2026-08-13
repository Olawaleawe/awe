#' Wrap a fitted model into a common AWEWrapper interface
#'
#' Bundles a fitted model together with its training data, prediction
#' function, target name, and metadata into a single object with a
#' consistent \code{predict()} method, regardless of which underlying
#' engine (lm, glm, rpart, randomForest, xgboost, ...) produced it. This is
#' what the rest of the "wrap" and "explain" pipeline operates on.
#'
#' @param model_result an \code{AWEModel} object (from \code{awe_model()}),
#'   or a raw fitted model object
#' @param which character, name of a specific candidate to wrap instead of
#'   the overall best model (only used when \code{model_result} is an
#'   \code{AWEModel}; see \code{names(model_result$candidates_fitted)}).
#'   Default \code{NULL} wraps the best model.
#' @param data data.frame used for training (required if \code{model_result}
#'   is a raw model rather than an \code{AWEModel})
#' @param target character target name (required if \code{model_result} is a
#'   raw model)
#' @param predict_fn optional custom prediction function
#'   \code{function(model, newdata)}
#' @return an object of class \code{AWEWrapper}
#' @export
#' @examples
#' m <- awe_model(mtcars, target = "mpg", k = 3)
#' w <- awe_wrap(m)                          # wraps the best model
#' w_tree <- awe_wrap(m, which = "decision_tree")  # wraps a specific candidate
awe_wrap <- function(model_result, which = NULL, data = NULL, target = NULL, predict_fn = NULL) {
  if (inherits(model_result, "AWEModel")) {
    nm <- which %||% model_result$best_name
    if (!nm %in% names(model_result$candidates_fitted)) {
      stop("'which' must be one of: ", paste(names(model_result$candidates_fitted), collapse = ", "))
    }
    prob_fn <- model_result$candidate_predict_prob_fns[[nm]]
    wrapper <- list(
      model = model_result$candidates_fitted[[nm]],
      model_name = nm,
      data = model_result$data,
      target = model_result$target,
      target_type = model_result$target_type,
      predictors = model_result$predictors,
      predict_fn = function(model, newdata, ttype = NULL) model_result$candidate_predict_fns[[nm]](model, newdata),
      predict_prob_fn = if (!is.null(prob_fn)) function(model, newdata) prob_fn(model, newdata) else NULL,
      all_candidates = model_result$candidates_fitted
    )
  } else {
    stopifnot(!is.null(data), !is.null(target))
    wrapper <- list(
      model = model_result,
      model_name = class(model_result)[1],
      data = data,
      target = target,
      target_type = .detect_target_type(data[[target]]),
      predictors = setdiff(names(data), target),
      predict_fn = predict_fn %||% function(model, newdata, ttype = NULL) as.numeric(stats::predict(model, newdata)),
      predict_prob_fn = NULL,
      all_candidates = stats::setNames(list(model_result), class(model_result)[1])
    )
  }
  class(wrapper) <- "AWEWrapper"
  wrapper
}

#' @export
predict.AWEWrapper <- function(object, newdata = NULL, ...) {
  newdata <- newdata %||% object$data
  object$predict_fn(object$model, newdata, object$target_type)
}

#' @export
print.AWEWrapper <- function(x, ...) {
  cat("AWE Wrapper\n")
  cat(sprintf("  Model: %s\n", x$model_name))
  cat(sprintf("  Target: %s (%s)\n", x$target, x$target_type))
  cat(sprintf("  Predictors: %d\n", length(x$predictors)))
  cat(sprintf("  Class probabilities available: %s\n", !is.null(x$predict_prob_fn)))
  invisible(x)
}
