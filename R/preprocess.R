#' Lightweight automatic preprocessing
#'
#' Median/mode-imputes missing values, drops zero-variance columns, and
#' returns a train/test split ready for modelling. This intentionally stays
#' simple (no external dependency) so that \code{awe()} always works with
#' base R alone; heavier pipelines (recipes, tidymodels) can be plugged in
#' by preprocessing the data before calling \code{awe()}.
#'
#' @param data data.frame
#' @param target character, name of the target column
#' @param test_prop proportion of rows held out for testing
#' @param stratify logical, whether to stratify the train/test split by the
#'   target. For binary/multiclass targets this samples \code{test_prop} of
#'   rows from each class, keeping class proportions consistent between
#'   train and test. For continuous targets it stratifies by quartile bins
#'   of the target so the two sets span a similar range. Set to
#'   \code{FALSE} for a simple random split.
#' @param seed random seed for the split
#' @return a list with \code{train}, \code{test}, and \code{dropped_vars}
#' @export
#' @examples
#' sp <- awe_preprocess(iris, target = "Species", stratify = TRUE)
#' prop.table(table(sp$train$Species))
#' prop.table(table(sp$test$Species))
awe_preprocess <- function(data, target, test_prop = 0.25, stratify = TRUE, seed = 42) {
  stopifnot(is.data.frame(data), target %in% names(data))

  dropped <- character(0)
  for (cn in names(data)) {
    if (cn == target) next
    col <- data[[cn]]
    if (is.numeric(col)) {
      if (stats::sd(col, na.rm = TRUE) == 0 || all(is.na(col))) dropped <- c(dropped, cn)
    } else {
      if (length(unique(stats::na.omit(col))) <= 1) dropped <- c(dropped, cn)
    }
  }
  if (length(dropped) > 0) data <- data[, setdiff(names(data), dropped), drop = FALSE]

  for (cn in names(data)) {
    col <- data[[cn]]
    if (anyNA(col)) {
      if (is.numeric(col)) {
        data[[cn]][is.na(col)] <- stats::median(col, na.rm = TRUE)
      } else {
        col <- as.factor(col)
        tab <- table(col)
        mode_val <- names(tab)[which.max(tab)]
        col[is.na(col)] <- mode_val
        data[[cn]] <- droplevels(col)
      }
    }
  }

  if (!is.numeric(data[[target]]) && !is.factor(data[[target]])) {
    data[[target]] <- as.factor(data[[target]])
  }

  set.seed(seed)
  n <- nrow(data)

  if (isTRUE(stratify)) {
    ttype <- .detect_target_type(data[[target]])
    strata <- if (ttype == "continuous") {
      cut(data[[target]], breaks = stats::quantile(data[[target]], probs = seq(0, 1, .25),
                                                     na.rm = TRUE), include.lowest = TRUE)
    } else {
      as.factor(data[[target]])
    }
    test_idx <- unlist(lapply(split(seq_len(n), strata), function(idx) {
      n_test <- max(1, round(test_prop * length(idx)))
      n_test <- min(n_test, length(idx) - 1)  # always leave >=1 row for training
      if (length(idx) < 2) return(integer(0))
      sample(idx, size = n_test)
    }))
  } else {
    test_idx <- sample(seq_len(n), size = round(test_prop * n))
  }

  list(
    train = data[-test_idx, , drop = FALSE],
    test = data[test_idx, , drop = FALSE],
    dropped_vars = dropped
  )
}

