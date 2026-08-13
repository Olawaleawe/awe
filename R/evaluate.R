#' Evaluate a wrapped model on held-out data
#'
#' Computes classification metrics (accuracy, precision, recall, F1,
#' confusion matrix) or regression metrics (RMSE, MAE, MAPE, R-squared)
#' depending on the target type.
#'
#' @param wrapper an \code{AWEWrapper} object
#' @param newdata data.frame to evaluate on (e.g. a held-out test set)
#' @return an object of class \code{AWEEvaluation}
#' @export
awe_evaluate <- function(wrapper, newdata) {
  stopifnot(inherits(wrapper, "AWEWrapper"))
  target <- wrapper$target
  ttype <- wrapper$target_type
  actual <- newdata[[target]]
  pred <- wrapper$predict_fn(wrapper$model, newdata, ttype)

  if (ttype == "continuous") {
    pred <- as.numeric(pred)
    resid <- actual - pred
    rmse <- sqrt(mean(resid^2, na.rm = TRUE))
    mae <- mean(abs(resid), na.rm = TRUE)
    mape <- mean(abs(resid / actual), na.rm = TRUE) * 100
    ss_res <- sum(resid^2, na.rm = TRUE)
    ss_tot <- sum((actual - mean(actual, na.rm = TRUE))^2, na.rm = TRUE)
    r2 <- 1 - ss_res / ss_tot
    metrics <- list(RMSE = rmse, MAE = mae, MAPE = mape, R2 = r2)
    confusion <- NULL
  } else {
    pred <- as.character(pred)
    actual_c <- as.character(actual)
    levs <- union(unique(actual_c), unique(pred))
    confusion <- table(factor(actual_c, levels = levs), factor(pred, levels = levs),
                        dnn = c("Actual", "Predicted"))
    accuracy <- sum(diag(confusion)) / sum(confusion)
    per_class <- do.call(rbind, lapply(levs, function(cl) {
      tp <- confusion[cl, cl]
      fp <- sum(confusion[, cl]) - tp
      fn <- sum(confusion[cl, ]) - tp
      precision <- if ((tp + fp) == 0) NA else tp / (tp + fp)
      recall <- if ((tp + fn) == 0) NA else tp / (tp + fn)
      f1 <- if (is.na(precision) || is.na(recall) || (precision + recall) == 0) NA else
        2 * precision * recall / (precision + recall)
      data.frame(class = cl, precision = precision, recall = recall, f1 = f1)
    }))
    metrics <- list(
      accuracy = accuracy,
      macro_precision = mean(per_class$precision, na.rm = TRUE),
      macro_recall = mean(per_class$recall, na.rm = TRUE),
      macro_f1 = mean(per_class$f1, na.rm = TRUE),
      per_class = per_class
    )
  }

  out <- list(target_type = ttype, metrics = metrics, confusion = confusion)
  class(out) <- "AWEEvaluation"
  out
}

#' @export
print.AWEEvaluation <- function(x, ...) {
  cat("AWE Evaluation\n")
  if (x$target_type == "continuous") {
    cat(sprintf("  RMSE: %.4f | MAE: %.4f | MAPE: %.2f%% | R2: %.4f\n",
                x$metrics$RMSE, x$metrics$MAE, x$metrics$MAPE, x$metrics$R2))
  } else {
    cat(sprintf("  Accuracy: %.4f | Macro-Precision: %.4f | Macro-Recall: %.4f | Macro-F1: %.4f\n",
                x$metrics$accuracy, x$metrics$macro_precision,
                x$metrics$macro_recall, x$metrics$macro_f1))
    cat("  Confusion matrix:\n")
    print(x$confusion)
  }
  invisible(x)
}
