#' Hyperparameter tuning by grid search
#'
#' A light-weight, dependency-free (beyond the modelling engine itself)
#' grid-search tuner, in the spirit of \pkg{caret}'s \code{train()} with a
#' \code{tuneGrid}. Cross-validates every combination of hyperparameters in
#' \code{grid} and refits the best combination on the full data set.
#'
#' @param data data.frame
#' @param target character, name of the target column
#' @param model one of \code{"decision_tree"}, \code{"random_forest"},
#'   \code{"glmnet"}, \code{"svm_radial"}
#' @param grid optional data.frame of hyperparameter combinations to try
#'   (column names depend on \code{model}: \code{cp} for
#'   \code{decision_tree}; \code{mtry} for \code{random_forest};
#'   \code{alpha} for \code{glmnet}; \code{cost}/\code{gamma} for
#'   \code{svm_radial}). Default \code{NULL} uses a sensible built-in grid.
#' @param k number of cross-validation folds
#' @param seed random seed
#' @return an object of class \code{AWETune} with \code{results} (the grid
#'   plus CV scores), \code{best_params}, and \code{wrapper} (an
#'   \code{AWEWrapper} fit with the best hyperparameters on the full data)
#' @export
#' @examples
#' tn <- awe_tune(mtcars, target = "mpg", model = "decision_tree", k = 3)
#' tn$best_params
awe_tune <- function(data, target, model = c("decision_tree", "random_forest", "glmnet", "svm_radial"),
                      grid = NULL, k = 5, seed = 42) {
  model <- match.arg(model)
  stopifnot(is.data.frame(data), target %in% names(data))
  y <- data[[target]]
  ttype <- .detect_target_type(y)
  if (ttype != "continuous") data[[target]] <- as.factor(y)
  predictors <- setdiff(names(data), target)
  fml <- stats::as.formula(paste(target, "~ ."))
  numeric_only <- all(vapply(data[predictors], is.numeric, logical(1)))

  if (model == "random_forest" && !.has_pkg("randomForest")) stop("awe_tune(model = 'random_forest') requires the 'randomForest' package.")
  if (model == "glmnet" && (!.has_pkg("glmnet") || !numeric_only)) stop("awe_tune(model = 'glmnet') requires the 'glmnet' package and all-numeric predictors.")
  if (model == "svm_radial" && !.has_pkg("e1071")) stop("awe_tune(model = 'svm_radial') requires the 'e1071' package.")

  default_grid <- switch(model,
    decision_tree = expand.grid(cp = c(0.001, 0.005, 0.01, 0.05, 0.1)),
    random_forest = expand.grid(mtry = unique(pmax(1, round(sqrt(length(predictors)) * c(0.5, 1, 1.5, 2))))),
    glmnet = expand.grid(alpha = c(0, 0.25, 0.5, 0.75, 1)),
    svm_radial = expand.grid(cost = c(0.1, 1, 10), gamma = c(0.01, 0.1, 1))
  )
  grid <- grid %||% default_grid

  fit_one <- function(train, params) {
    switch(model,
      decision_tree = rpart::rpart(fml, data = train, method = if (ttype == "continuous") "anova" else "class",
                                    control = rpart::rpart.control(cp = params$cp)),
      random_forest = randomForest::randomForest(fml, data = train, mtry = params$mtry),
      glmnet = {
        x <- as.matrix(train[predictors]); yv <- train[[target]]
        fam <- if (ttype == "continuous") "gaussian" else if (ttype == "binary") "binomial" else "multinomial"
        glmnet::cv.glmnet(x, yv, alpha = params$alpha, family = fam)
      },
      svm_radial = e1071::svm(fml, data = train,
                               type = if (ttype == "continuous") "eps-regression" else "C-classification",
                               kernel = "radial", cost = params$cost, gamma = params$gamma)
    )
  }
  predict_one <- function(fit, newdata) {
    if (model == "glmnet") {
      x <- as.matrix(newdata[predictors])
      p <- stats::predict(fit, x, s = "lambda.min", type = if (ttype == "continuous") "response" else "class")
      if (ttype == "continuous") as.numeric(p) else as.character(p)
    } else if (model == "decision_tree" && ttype != "continuous") {
      as.character(stats::predict(fit, newdata, type = "class"))
    } else if (ttype == "continuous") {
      as.numeric(stats::predict(fit, newdata))
    } else {
      as.character(stats::predict(fit, newdata))
    }
  }
  score_fold <- function(pred, actual) {
    if (ttype == "continuous") sqrt(mean((pred - actual)^2, na.rm = TRUE))
    else mean(as.character(pred) == as.character(actual), na.rm = TRUE)
  }

  folds <- .make_folds(nrow(data), k = k, seed = seed)
  grid$mean_score <- NA_real_
  grid$sd_score <- NA_real_
  for (gi in seq_len(nrow(grid))) {
    params <- grid[gi, , drop = FALSE]
    fold_scores <- rep(NA_real_, k)
    ok <- TRUE
    for (fi in seq_len(k)) {
      train <- data[folds != fi, , drop = FALSE]
      test <- data[folds == fi, , drop = FALSE]
      fit <- tryCatch(.quiet(fit_one(train, params)), error = function(e) NULL)
      if (is.null(fit)) { ok <- FALSE; break }
      pred <- tryCatch(.quiet(predict_one(fit, test)), error = function(e) NULL)
      if (is.null(pred)) { ok <- FALSE; break }
      fold_scores[fi] <- score_fold(pred, test[[target]])
    }
    if (ok) {
      grid$mean_score[gi] <- mean(fold_scores)
      grid$sd_score[gi] <- stats::sd(fold_scores)
    }
  }

  metric_name <- if (ttype == "continuous") "RMSE" else "Accuracy"
  valid <- grid[!is.na(grid$mean_score), , drop = FALSE]
  if (nrow(valid) == 0) stop("No hyperparameter combination could be fit on this data.")
  best_idx <- if (metric_name == "RMSE") which.min(valid$mean_score) else which.max(valid$mean_score)
  best_params <- valid[best_idx, setdiff(names(valid), c("mean_score", "sd_score")), drop = FALSE]

  final_fit <- .quiet(fit_one(data, best_params))
  wrapper <- list(
    model = final_fit,
    model_name = paste0(model, "_tuned"),
    data = data,
    target = target,
    target_type = ttype,
    predictors = predictors,
    predict_fn = function(m, newdata, ttype2 = NULL) predict_one(m, newdata),
    predict_prob_fn = NULL,
    all_candidates = stats::setNames(list(final_fit), paste0(model, "_tuned"))
  )
  class(wrapper) <- "AWEWrapper"

  out <- list(model = model, metric = metric_name, results = grid,
              best_params = best_params, wrapper = wrapper)
  class(out) <- "AWETune"
  out
}

#' @export
print.AWETune <- function(x, ...) {
  cat("AWE Hyperparameter Tuning:", x$model, "\n")
  cat("  Grid results:\n")
  print(x$results, row.names = FALSE)
  cat("  Best parameters:\n")
  print(x$best_params, row.names = FALSE)
  invisible(x)
}
