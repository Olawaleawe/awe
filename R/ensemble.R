#' Build a model ensemble from the top cross-validated candidates
#'
#' Combines the top \code{top_n} candidates from an \code{\link{awe_model}}
#' leaderboard into a single ensemble: a performance-weighted average for
#' continuous targets, or a performance-weighted majority vote for
#' classification targets. The result is an \code{AWEWrapper} (subclassed
#' \code{AWEEnsemble}) so it works everywhere a normal wrapper does --
#' \code{predict()}, \code{\link{awe_evaluate}}, \code{\link{awe_explain}},
#' \code{\link{varImp}}.
#'
#' @param model_result an \code{AWEModel} object (from \code{awe_model()})
#' @param top_n how many of the best cross-validated candidates to combine
#' @return an object of class \code{c("AWEEnsemble", "AWEWrapper")}
#' @export
#' @examples
#' m <- awe_model(mtcars, target = "mpg", k = 3)
#' ens <- awe_ensemble(m, top_n = 3)
#' print(ens)
#' predict(ens, newdata = mtcars[1:5, ])
awe_ensemble <- function(model_result, top_n = 3) {
  stopifnot(inherits(model_result, "AWEModel"))
  lb <- model_result$leaderboard
  top_names <- utils::head(lb$model, top_n)
  top_names <- intersect(top_names, names(model_result$candidates_fitted))
  if (length(top_names) < 2) {
    stop("Need at least two successfully fitted candidates to build an ensemble; ",
         "only found: ", paste(top_names, collapse = ", "))
  }
  ttype <- model_result$target_type
  scores <- lb$mean_score[match(top_names, lb$model)]
  weights <- if (ttype == "continuous") {
    inv <- 1 / pmax(scores, 1e-6)
    inv / sum(inv)
  } else {
    scores / sum(scores)
  }
  names(weights) <- top_names

  predict_fn <- function(model, newdata, ttype2 = NULL) {
    preds <- lapply(top_names, function(nm) {
      model_result$candidate_predict_fns[[nm]](model_result$candidates_fitted[[nm]], newdata)
    })
    if (ttype == "continuous") {
      mat <- do.call(cbind, lapply(preds, as.numeric))
      as.numeric(mat %*% weights)
    } else {
      mat <- do.call(cbind, lapply(preds, as.character))
      apply(mat, 1, function(row) {
        tab <- tapply(weights, row, sum)
        names(tab)[which.max(tab)]
      })
    }
  }

  wrapper <- list(
    model = top_names,
    model_name = paste0("ensemble[", paste(top_names, collapse = "+"), "]"),
    data = model_result$data,
    target = model_result$target,
    target_type = ttype,
    predictors = model_result$predictors,
    predict_fn = predict_fn,
    predict_prob_fn = NULL,
    weights = weights,
    members = top_names,
    all_candidates = model_result$candidates_fitted
  )
  class(wrapper) <- c("AWEEnsemble", "AWEWrapper")
  wrapper
}

#' @export
print.AWEEnsemble <- function(x, ...) {
  cat("AWE Ensemble\n")
  cat(sprintf("  Target: %s (%s)\n", x$target, x$target_type))
  cat("  Members and weights:\n")
  w <- sort(x$weights, decreasing = TRUE)
  for (nm in names(w)) cat(sprintf("    - %s: %.3f\n", nm, w[nm]))
  invisible(x)
}
