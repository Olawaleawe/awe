#' Automatic feature selection
#'
#' Screens predictors using up to three filters, in the spirit of
#' \pkg{caret}'s \code{nearZeroVar()} / \code{findCorrelation()}:
#' \itemize{
#'   \item \strong{Near-zero-variance}: drops predictors that are almost
#'     constant (a small number of unique values, one of which dominates).
#'   \item \strong{Correlation}: among numeric predictors, drops one of any
#'     pair correlated above \code{corr_cutoff} (keeping the one with lower
#'     mean absolute correlation to the rest).
#'   \item \strong{Univariate association with the target}: scores every
#'     remaining predictor's association with the target (correlation for
#'     numeric-numeric, ANOVA F-statistic for numeric-categorical or
#'     categorical-numeric, Cramer's V for categorical-categorical) and
#'     optionally keeps only the top \code{top_n}.
#' }
#'
#' @param data data.frame
#' @param target character, name of the target column (excluded from
#'   filtering; used only for the univariate scores)
#' @param nzv logical, apply the near-zero-variance filter
#' @param freq_cutoff ratio of the most common to second-most-common value
#'   above which a predictor is flagged as near-zero-variance
#' @param unique_cutoff percentage of unique values below which a predictor
#'   is flagged as near-zero-variance
#' @param correlation logical, apply the pairwise correlation filter
#' @param corr_cutoff absolute correlation above which one of a pair of
#'   numeric predictors is dropped
#' @param top_n optional integer, keep only the top \code{top_n} remaining
#'   predictors by univariate association with the target (\code{NULL}
#'   keeps all that survive the nzv/correlation filters)
#' @return an object of class \code{AWEFeatureSelection}: a list with
#'   \code{selected} (character vector of kept predictors), \code{dropped}
#'   (named list of dropped variables per filter), \code{scores} (data.frame
#'   of univariate scores), and \code{data} (the input data subset to the
#'   selected predictors plus the target)
#' @export
#' @examples
#' fs <- awe_select_features(mtcars, target = "mpg", top_n = 5)
#' fs$selected
awe_select_features <- function(data, target, nzv = TRUE, freq_cutoff = 19,
                                 unique_cutoff = 10, correlation = TRUE,
                                 corr_cutoff = 0.9, top_n = NULL) {
  stopifnot(is.data.frame(data), target %in% names(data))
  predictors <- setdiff(names(data), target)
  types <- .column_types(data)[predictors]

  dropped <- list(near_zero_variance = character(0), correlated = character(0))

  keep <- predictors
  if (isTRUE(nzv)) {
    is_nzv <- vapply(keep, function(v) {
      x <- stats::na.omit(data[[v]])
      if (length(x) == 0) return(TRUE)
      tab <- sort(table(x), decreasing = TRUE)
      freq_ratio <- if (length(tab) < 2) Inf else tab[1] / tab[2]
      pct_unique <- 100 * length(tab) / length(x)
      (freq_ratio > freq_cutoff) && (pct_unique < unique_cutoff)
    }, logical(1))
    dropped$near_zero_variance <- keep[is_nzv]
    keep <- keep[!is_nzv]
  }

  if (isTRUE(correlation) && length(keep) > 1) {
    num_keep <- keep[types[keep] == "numeric"]
    if (length(num_keep) > 1) {
      cm <- suppressWarnings(stats::cor(data[num_keep], use = "pairwise.complete.obs"))
      cm[is.na(cm)] <- 0
      to_drop <- character(0)
      repeat {
        diag(cm) <- 0
        worst <- which(abs(cm) == max(abs(cm)), arr.ind = TRUE)
        if (length(worst) == 0 || max(abs(cm)) <= corr_cutoff) break
        i <- worst[1, 1]; j <- worst[1, 2]
        mean_i <- mean(abs(cm[i, ])); mean_j <- mean(abs(cm[j, ]))
        drop_idx <- if (mean_i > mean_j) i else j
        to_drop <- c(to_drop, rownames(cm)[drop_idx])
        cm <- cm[-drop_idx, -drop_idx, drop = FALSE]
        if (nrow(cm) < 2) break
      }
      dropped$correlated <- unique(to_drop)
      keep <- setdiff(keep, dropped$correlated)
    }
  }

  score_one <- function(v) {
    x <- data[[v]]; y <- data[[target]]
    tt <- .detect_target_type(y)
    vt <- types[[v]]
    tryCatch({
      if (vt == "numeric" && tt == "continuous") {
        abs(stats::cor(x, y, use = "pairwise.complete.obs"))
      } else if (vt == "numeric" && tt != "continuous") {
        fit <- stats::aov(x ~ as.factor(y))
        summary(fit)[[1]][["F value"]][1]
      } else if (vt != "numeric" && tt == "continuous") {
        fit <- stats::aov(y ~ as.factor(x))
        summary(fit)[[1]][["F value"]][1]
      } else {
        tab <- table(x, y)
        chi <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
        as.numeric(sqrt((chi$statistic / sum(tab)) / (min(dim(tab)) - 1)))
      }
    }, error = function(e) NA_real_)
  }
  scores <- data.frame(
    variable = keep,
    score = vapply(keep, score_one, numeric(1)),
    stringsAsFactors = FALSE
  )
  scores <- scores[order(-scores$score), ]
  rownames(scores) <- NULL

  if (!is.null(top_n) && top_n < nrow(scores)) {
    keep <- utils::head(scores$variable, top_n)
  }

  out <- list(
    selected = keep,
    dropped = dropped,
    scores = scores,
    data = data[, c(keep, target), drop = FALSE]
  )
  class(out) <- "AWEFeatureSelection"
  out
}

#' @export
print.AWEFeatureSelection <- function(x, ...) {
  cat("AWE Feature Selection\n")
  cat(sprintf("  Selected %d predictor(s): %s\n", length(x$selected), paste(x$selected, collapse = ", ")))
  if (length(x$dropped$near_zero_variance) > 0) {
    cat(sprintf("  Dropped (near-zero-variance): %s\n", paste(x$dropped$near_zero_variance, collapse = ", ")))
  }
  if (length(x$dropped$correlated) > 0) {
    cat(sprintf("  Dropped (correlated): %s\n", paste(x$dropped$correlated, collapse = ", ")))
  }
  cat("  Univariate scores:\n")
  print(utils::head(x$scores, 15), row.names = FALSE)
  invisible(x)
}
