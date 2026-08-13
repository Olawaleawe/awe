#' Quietly run an expression, discarding routine convergence/verbosity
#' warnings and messages emitted by modelling engines (glm, nnet, glmnet,
#' gbm, randomForest, xgboost, ...), while still letting real errors
#' propagate.
#' @keywords internal
#' @noRd
.quiet <- function(expr) {
  withCallingHandlers(
    suppressMessages(suppressWarnings(expr)),
    warning = function(w) invokeRestart("muffleWarning")
  )
}

#' One-hot / numeric design matrix for engines that require pure numeric
#' input (k-NN, elastic net, ridge/lasso, PLS)
#' @keywords internal
#' @noRd
.numeric_design_matrix <- function(newdata, predictors, reference_data) {
  full <- rbind(reference_data[predictors], newdata[predictors])
  mm <- stats::model.matrix(~ . - 1, data = full)
  mm[(nrow(reference_data) + 1):nrow(mm), , drop = FALSE]
}

#' Base-R k-nearest-neighbour regression (no extra dependency): predicts the
#' mean of the k nearest neighbours' target values in a standardised numeric
#' design-matrix space.
#' @keywords internal
#' @noRd
.knn_regress <- function(train_x, train_y, test_x, k) {
  mu <- colMeans(train_x); sdv <- apply(train_x, 2, stats::sd)
  sdv[sdv == 0 | is.na(sdv)] <- 1
  tr <- scale(train_x, center = mu, scale = sdv)
  te <- scale(test_x, center = mu, scale = sdv)
  vapply(seq_len(nrow(te)), function(i) {
    d <- sqrt(rowSums(sweep(tr, 2, te[i, ], `-`)^2))
    mean(train_y[order(d)[seq_len(min(k, length(d)))]])
  }, numeric(1))
}

#' Build the bank of candidate model specifications for a given target type
#'
#' Each candidate is a list with a \code{fit(train)} closure, a
#' \code{predict(model, newdata)} closure, and (for classification
#' candidates that support it) an optional \code{predict_prob(model,
#' newdata)} closure returning a matrix of class probabilities (used by
#' \code{\link{plot_roc}}). This registry is what makes \code{awe_model()}
#' extensible in a \pkg{caret}-like way: candidates always include base-R
#' learners so nothing here ever requires an internet connection or a
#' compiled toolchain, and optional engines are added automatically
#' whenever installed: \pkg{randomForest}, \pkg{ranger}, \pkg{xgboost},
#' \pkg{nnet}, \pkg{e1071} (SVM, naive Bayes), \pkg{kernlab} (SVM),
#' \pkg{glmnet} (ridge/lasso/elastic net), \pkg{gbm}, \pkg{class} (k-NN
#' classification), \pkg{MASS} (LDA/QDA/robust regression), \pkg{earth}
#' (MARS), and \pkg{pls} (partial least squares).
#'
#' @keywords internal
#' @noRd
.model_registry <- function(data, target, predictors, ttype, fml) {
  reg <- list()

  add <- function(name, fit, predict_fn, predict_prob = NULL) {
    reg[[name]] <<- list(fit = fit, predict = predict_fn, predict_prob = predict_prob)
  }

  numeric_only <- all(vapply(data[predictors], is.numeric, logical(1)))

  if (ttype == "continuous") {
    add("linear_regression",
        function(train) .quiet(stats::lm(fml, data = train)),
        function(model, newdata) as.numeric(.quiet(stats::predict(model, newdata))))

    add("decision_tree",
        function(train) .quiet(rpart::rpart(fml, data = train, method = "anova")),
        function(model, newdata) as.numeric(.quiet(stats::predict(model, newdata))))

    add("knn_regression",
        function(train) list(x = .numeric_design_matrix(train, predictors, train),
                              y = train[[target]], k = max(1, min(7, floor(sqrt(nrow(train)))))),
        function(model, newdata) {
          test_x <- .numeric_design_matrix(newdata, predictors, newdata)
          common <- intersect(colnames(model$x), colnames(test_x))
          .knn_regress(model$x[, common, drop = FALSE], model$y, test_x[, common, drop = FALSE], model$k)
        })

    if (.has_pkg("MASS")) {
      add("robust_regression",
          function(train) .quiet(MASS::rlm(fml, data = train, maxit = 40)),
          function(model, newdata) as.numeric(.quiet(stats::predict(model, newdata))))
    }
    if (.has_pkg("earth")) {
      add("mars",
          function(train) .quiet(earth::earth(fml, data = train)),
          function(model, newdata) as.numeric(.quiet(stats::predict(model, newdata))))
    }
    if (.has_pkg("pls") && numeric_only && length(predictors) >= 2) {
      add("pls_regression",
          function(train) .quiet(pls::plsr(fml, data = train, scale = TRUE, validation = "none",
                                            ncomp = min(5, length(predictors)))),
          function(model, newdata) {
            ncomp <- model$ncomp
            as.numeric(.quiet(stats::predict(model, newdata, ncomp = ncomp)))
          })
    }
    if (.has_pkg("randomForest")) {
      add("random_forest",
          function(train) .quiet(randomForest::randomForest(fml, data = train)),
          function(model, newdata) as.numeric(.quiet(stats::predict(model, newdata))))
    }
    if (.has_pkg("ranger")) {
      add("ranger",
          function(train) .quiet(ranger::ranger(fml, data = train)),
          function(model, newdata) as.numeric(.quiet(stats::predict(model, newdata))$predictions))
    }
    if (.has_pkg("e1071")) {
      add("svm_radial",
          function(train) .quiet(e1071::svm(fml, data = train, type = "eps-regression", kernel = "radial")),
          function(model, newdata) as.numeric(.quiet(stats::predict(model, newdata))))
      add("svm_linear",
          function(train) .quiet(e1071::svm(fml, data = train, type = "eps-regression", kernel = "linear")),
          function(model, newdata) as.numeric(.quiet(stats::predict(model, newdata))))
    }
    if (.has_pkg("glmnet") && numeric_only) {
      add("ridge_regression",
          function(train) {
            x <- as.matrix(train[predictors]); y <- train[[target]]
            .quiet(glmnet::cv.glmnet(x, y, alpha = 0))
          },
          function(model, newdata) as.numeric(.quiet(stats::predict(model, as.matrix(newdata[predictors]), s = "lambda.min"))))
      add("lasso_regression",
          function(train) {
            x <- as.matrix(train[predictors]); y <- train[[target]]
            .quiet(glmnet::cv.glmnet(x, y, alpha = 1))
          },
          function(model, newdata) as.numeric(.quiet(stats::predict(model, as.matrix(newdata[predictors]), s = "lambda.min"))))
      add("elastic_net",
          function(train) {
            x <- as.matrix(train[predictors]); y <- train[[target]]
            .quiet(glmnet::cv.glmnet(x, y, alpha = 0.5))
          },
          function(model, newdata) as.numeric(.quiet(stats::predict(model, as.matrix(newdata[predictors]), s = "lambda.min"))))
    }
    if (.has_pkg("gbm")) {
      add("gradient_boosting",
          function(train) .quiet(gbm::gbm(fml, data = train, distribution = "gaussian",
                                           n.trees = 100, verbose = FALSE,
                                           n.minobsinnode = max(1, min(10, floor(nrow(train) / 5))),
                                           bag.fraction = 1)),
          function(model, newdata) as.numeric(.quiet(stats::predict(model, newdata, n.trees = 100))))
    }
    if (.has_pkg("xgboost") && numeric_only) {
      add("xgboost",
          function(train) {
            mm <- as.matrix(train[predictors])
            .quiet(xgboost::xgboost(data = mm, label = train[[target]], nrounds = 50,
                                     objective = "reg:squarederror", verbose = 0))
          },
          function(model, newdata) as.numeric(.quiet(stats::predict(model, as.matrix(newdata[predictors])))))
    }
  } else {
    levs <- levels(as.factor(data[[target]]))
    binary <- length(levs) == 2

    add("logistic_or_multinomial",
        function(train) {
          if (nlevels(droplevels(train[[target]])) <= 2) {
            .quiet(stats::glm(fml, data = train, family = stats::binomial()))
          } else if (.has_pkg("nnet")) {
            .quiet(nnet::multinom(fml, data = train, trace = FALSE))
          } else {
            .quiet(stats::glm(fml, data = train, family = stats::binomial()))
          }
        },
        function(model, newdata) {
          if (inherits(model, "glm")) {
            p <- .quiet(stats::predict(model, newdata, type = "response"))
            ifelse(p > 0.5, levs[2], levs[1])
          } else {
            as.character(.quiet(stats::predict(model, newdata, type = "class")))
          }
        },
        predict_prob = if (binary) function(model, newdata) {
          if (inherits(model, "glm")) {
            p <- as.numeric(.quiet(stats::predict(model, newdata, type = "response")))
            cbind(matrix(1 - p, ncol = 1, dimnames = list(NULL, levs[1])), matrix(p, ncol = 1, dimnames = list(NULL, levs[2])))
          } else {
            .quiet(stats::predict(model, newdata, type = "probs"))
          }
        } else NULL)

    add("decision_tree",
        function(train) .quiet(rpart::rpart(fml, data = train, method = "class")),
        function(model, newdata) as.character(.quiet(stats::predict(model, newdata, type = "class"))),
        predict_prob = function(model, newdata) .quiet(stats::predict(model, newdata, type = "prob")))

    if (.has_pkg("MASS") && numeric_only) {
      add("lda",
          function(train) .quiet(MASS::lda(fml, data = train)),
          function(model, newdata) as.character(.quiet(stats::predict(model, newdata))$class),
          predict_prob = function(model, newdata) .quiet(stats::predict(model, newdata))$posterior)
      if (length(predictors) < nrow(data)) {
        add("qda",
            function(train) .quiet(MASS::qda(fml, data = train)),
            function(model, newdata) as.character(.quiet(stats::predict(model, newdata))$class),
            predict_prob = function(model, newdata) .quiet(stats::predict(model, newdata))$posterior)
      }
    }

    if (.has_pkg("glmnet") && numeric_only) {
      fam <- if (binary) "binomial" else "multinomial"
      add("regularized_logistic",
          function(train) {
            x <- as.matrix(train[predictors]); y <- train[[target]]
            .quiet(glmnet::cv.glmnet(x, y, family = fam, alpha = 0.5))
          },
          function(model, newdata) {
            x <- as.matrix(newdata[predictors])
            as.character(.quiet(stats::predict(model, x, s = "lambda.min", type = "class")))
          },
          predict_prob = if (binary) function(model, newdata) {
            x <- as.matrix(newdata[predictors])
            p <- as.numeric(.quiet(stats::predict(model, x, s = "lambda.min", type = "response")))
            cbind(matrix(1 - p, ncol = 1, dimnames = list(NULL, levs[1])), matrix(p, ncol = 1, dimnames = list(NULL, levs[2])))
          } else NULL)
    }

    if (.has_pkg("randomForest")) {
      add("random_forest",
          function(train) .quiet(randomForest::randomForest(fml, data = train)),
          function(model, newdata) as.character(.quiet(stats::predict(model, newdata))),
          predict_prob = function(model, newdata) .quiet(stats::predict(model, newdata, type = "prob")))
    }
    if (.has_pkg("ranger")) {
      add("ranger",
          function(train) .quiet(ranger::ranger(fml, data = train, probability = FALSE)),
          function(model, newdata) as.character(.quiet(stats::predict(model, newdata))$predictions))
      add("ranger_prob",
          function(train) .quiet(ranger::ranger(fml, data = train, probability = TRUE)),
          function(model, newdata) {
            p <- .quiet(stats::predict(model, newdata))$predictions
            colnames(p)[max.col(p, ties.method = "first")]
          },
          predict_prob = function(model, newdata) .quiet(stats::predict(model, newdata))$predictions)
    }
    if (.has_pkg("nnet")) {
      add("neural_net",
          function(train) .quiet(nnet::nnet(fml, data = train, size = 5, trace = FALSE, MaxNWts = 5000)),
          function(model, newdata) as.character(.quiet(stats::predict(model, newdata, type = "class"))))
    }
    if (.has_pkg("e1071")) {
      add("svm_radial",
          function(train) .quiet(e1071::svm(fml, data = train, type = "C-classification", kernel = "radial", probability = TRUE)),
          function(model, newdata) as.character(.quiet(stats::predict(model, newdata))),
          predict_prob = function(model, newdata) {
            p <- .quiet(stats::predict(model, newdata, probability = TRUE))
            attr(p, "probabilities")[, levs, drop = FALSE]
          })
      add("svm_linear",
          function(train) .quiet(e1071::svm(fml, data = train, type = "C-classification", kernel = "linear")),
          function(model, newdata) as.character(.quiet(stats::predict(model, newdata))))
      add("naive_bayes",
          function(train) .quiet(e1071::naiveBayes(fml, data = train)),
          function(model, newdata) as.character(.quiet(stats::predict(model, newdata))),
          predict_prob = function(model, newdata) .quiet(stats::predict(model, newdata, type = "raw")))
    }
    if (.has_pkg("kernlab")) {
      add("svm_kernlab",
          function(train) .quiet(kernlab::ksvm(fml, data = train, kernel = "rbfdot", prob.model = TRUE)),
          function(model, newdata) as.character(.quiet(kernlab::predict(model, newdata))),
          predict_prob = function(model, newdata) .quiet(kernlab::predict(model, newdata, type = "probabilities")))
    }
    if (.has_pkg("class")) {
      add("knn",
          function(train) list(train_x = .numeric_design_matrix(train, predictors, train),
                                train_y = train[[target]], k = max(1, min(5, floor(sqrt(nrow(train)))))),
          function(model, newdata) {
            test_x <- .numeric_design_matrix(newdata, predictors, newdata)
            common <- intersect(colnames(model$train_x), colnames(test_x))
            as.character(.quiet(class::knn(model$train_x[, common, drop = FALSE],
                                            test_x[, common, drop = FALSE],
                                            cl = model$train_y, k = model$k)))
          })
    }
    if (.has_pkg("gbm") && binary) {
      add("gradient_boosting",
          function(train) {
            train2 <- train
            train2[[target]] <- as.numeric(as.factor(train2[[target]])) - 1
            .quiet(gbm::gbm(fml, data = train2, distribution = "bernoulli", n.trees = 100, verbose = FALSE,
                             n.minobsinnode = max(1, min(10, floor(nrow(train2) / 5))), bag.fraction = 1))
          },
          function(model, newdata) {
            p <- .quiet(stats::predict(model, newdata, n.trees = 100, type = "response"))
            ifelse(p > 0.5, levs[2], levs[1])
          },
          predict_prob = function(model, newdata) {
            p <- as.numeric(.quiet(stats::predict(model, newdata, n.trees = 100, type = "response")))
            cbind(matrix(1 - p, ncol = 1, dimnames = list(NULL, levs[1])), matrix(p, ncol = 1, dimnames = list(NULL, levs[2])))
          })
    }
  }

  reg
}

#' Automatic model selection
#'
#' Trains a bank of candidate models appropriate to the detected target type
#' (continuous, binary, or multiclass), evaluates each with k-fold
#' cross-validation, and returns every fitted candidate plus the best one --
#' in the spirit of \pkg{caret}'s \code{train()}, but with zero required
#' dependencies beyond base R and \pkg{rpart}.
#'
#' Candidates always include dependable base-R learners (\code{lm}/\code{glm},
#' \code{rpart} trees, and a base-R k-NN) so the function never fails for
#' lack of a suggested package. When installed, the following are added
#' automatically as extra candidates: \pkg{randomForest}, \pkg{ranger},
#' \pkg{xgboost}, \pkg{nnet}, \pkg{e1071} (SVM, naive Bayes), \pkg{kernlab}
#' (SVM), \pkg{glmnet} (ridge/lasso/elastic net/regularized logistic),
#' \pkg{gbm}, \pkg{class} (k-NN classification), \pkg{MASS} (LDA/QDA/robust
#' regression), \pkg{earth} (MARS), and \pkg{pls} (partial least squares).
#' Routine engine warnings/messages (convergence notices, verbosity) are
#' silenced; genuine fitting failures still drop that one candidate with an
#' informative message. Use \code{\link{awe_registry}} to list every
#' candidate name available for a given target type without fitting
#' anything.
#'
#' @param data data.frame (already preprocessed, e.g. via
#'   \code{awe_preprocess()})
#' @param target character, name of the target column
#' @param k number of cross-validation folds
#' @param models optional character vector restricting which candidates to
#'   try (by name, e.g. \code{c("linear_regression", "random_forest")}).
#'   Default \code{NULL} tries every available candidate for the detected
#'   target type.
#' @param seed random seed
#' @return an object of class \code{AWEModel}
#' @export
#' @examples
#' m <- awe_model(mtcars, target = "mpg", k = 3)
#' print(m)
#' m2 <- awe_model(mtcars, target = "mpg", k = 3, models = c("linear_regression", "decision_tree"))
awe_model <- function(data, target, k = 5, models = NULL, seed = 42) {
  stopifnot(is.data.frame(data), target %in% names(data))
  y <- data[[target]]
  ttype <- .detect_target_type(y)
  if (ttype != "continuous") data[[target]] <- as.factor(y)
  predictors <- setdiff(names(data), target)
  fml <- stats::as.formula(paste(target, "~ ."))

  folds <- .make_folds(nrow(data), k = k, seed = seed)
  registry <- .model_registry(data, target, predictors, ttype, fml)
  if (!is.null(models)) registry <- registry[intersect(models, names(registry))]

  score_fold <- function(pred, actual, ttype) {
    if (ttype == "continuous") {
      sqrt(mean((pred - actual)^2, na.rm = TRUE))
    } else {
      mean(as.character(pred) == as.character(actual), na.rm = TRUE)
    }
  }

  cv_results <- list()
  fitted_full <- list()
  predict_fns <- list()
  predict_prob_fns <- list()
  for (nm in names(registry)) {
    fold_scores <- numeric(k)
    ok <- TRUE
    for (fi in seq_len(k)) {
      train <- data[folds != fi, , drop = FALSE]
      test <- data[folds == fi, , drop = FALSE]
      fit <- tryCatch(registry[[nm]]$fit(train), error = function(e) NULL)
      if (is.null(fit)) { ok <- FALSE; break }
      pred <- tryCatch(registry[[nm]]$predict(fit, test), error = function(e) NULL)
      if (is.null(pred)) { ok <- FALSE; break }
      fold_scores[fi] <- score_fold(pred, test[[target]], ttype)
    }
    if (ok && !any(is.na(fold_scores))) {
      cv_results[[nm]] <- fold_scores
      full_fit <- tryCatch(registry[[nm]]$fit(data), error = function(e) NULL)
      if (!is.null(full_fit)) {
        fitted_full[[nm]] <- full_fit
        predict_fns[[nm]] <- registry[[nm]]$predict
        if (!is.null(registry[[nm]]$predict_prob)) predict_prob_fns[[nm]] <- registry[[nm]]$predict_prob
      } else {
        cv_results[[nm]] <- NULL
      }
    } else {
      message(sprintf("[awe] candidate '%s' failed during cross-validation and was dropped", nm))
    }
  }

  if (length(cv_results) == 0) stop("No candidate model could be fit on this data.")

  metric_name <- if (ttype == "continuous") "RMSE" else "Accuracy"
  avg_scores <- vapply(cv_results, mean, numeric(1))
  best_name <- if (ttype == "continuous") names(which.min(avg_scores)) else names(which.max(avg_scores))

  leaderboard <- data.frame(
    model = names(avg_scores),
    metric = metric_name,
    mean_score = as.numeric(avg_scores),
    sd_score = vapply(cv_results, stats::sd, numeric(1)),
    stringsAsFactors = FALSE
  )
  leaderboard <- leaderboard[order(leaderboard$mean_score, decreasing = (metric_name == "Accuracy")), ]
  rownames(leaderboard) <- NULL

  out <- list(
    target = target,
    target_type = ttype,
    predictors = predictors,
    formula = fml,
    candidates_fitted = fitted_full,
    candidate_predict_fns = predict_fns,
    candidate_predict_prob_fns = predict_prob_fns,
    cv_scores = cv_results,
    leaderboard = leaderboard,
    best_name = best_name,
    best_model = fitted_full[[best_name]],
    predict_fn = function(model, newdata, ttype) predict_fns[[best_name]](model, newdata),
    data = data,
    seed = seed,
    k = k
  )
  class(out) <- "AWEModel"
  out
}

#' List available model candidate names
#'
#' Returns the names of every model candidate \code{\link{awe_model}} would
#' try for a given target type, without fitting anything, distinguishing
#' candidates that are always available (base R) from ones added only when
#' an optional package is installed.
#'
#' @param target_type one of \code{"continuous"}, \code{"binary"},
#'   \code{"multiclass"}
#' @return a data.frame with columns \code{model} and \code{requires}
#' @export
#' @examples
#' awe_registry("continuous")
awe_registry <- function(target_type = c("continuous", "binary", "multiclass")) {
  target_type <- match.arg(target_type)
  toy <- if (target_type == "continuous") {
    data.frame(y = stats::rnorm(20), x1 = stats::rnorm(20), x2 = stats::rnorm(20))
  } else if (target_type == "binary") {
    data.frame(y = factor(rep(c("a", "b"), 10)), x1 = stats::rnorm(20), x2 = stats::rnorm(20))
  } else {
    data.frame(y = factor(rep(c("a", "b", "c"), length.out = 21)), x1 = stats::rnorm(21), x2 = stats::rnorm(21))
  }
  reg <- .model_registry(toy, "y", c("x1", "x2"), target_type, stats::as.formula("y ~ ."))
  data.frame(model = names(reg), has_probabilities = vapply(reg, function(r) !is.null(r$predict_prob), logical(1)),
             stringsAsFactors = FALSE)
}

#' @export
print.AWEModel <- function(x, ...) {
  cat("AWE Model Selection\n")
  cat(sprintf("  Target: %s (%s)\n", x$target, x$target_type))
  cat(sprintf("  Candidates tried: %d\n", length(x$candidates_fitted)))
  cat("  Leaderboard:\n")
  print(x$leaderboard, row.names = FALSE)
  cat(sprintf("  Best model: %s\n", x$best_name))
  invisible(x)
}
