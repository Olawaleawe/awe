#' Automatic exploratory data summary
#'
#' Produces a structured, no-decisions-required summary of a data set:
#' dimensions, column types, missing values, outliers (IQR rule for numeric
#' columns), skewness/kurtosis, and a simple correlation matrix for numeric
#' columns.
#'
#' @param data a data.frame
#' @param target optional name of the target column, excluded from
#'   "predictor-only" diagnostics but still summarised
#' @return an object of class \code{AWEExplore} (a list)
#' @export
#' @examples
#' e <- awe_explore(mtcars)
#' print(e)
awe_explore <- function(data, target = NULL) {
  stopifnot(is.data.frame(data))
  types <- .column_types(data)

  n_missing <- vapply(data, function(col) sum(is.na(col)), integer(1))
  pct_missing <- round(100 * n_missing / nrow(data), 2)

  num_cols <- names(types)[types == "numeric"]
  cat_cols <- names(types)[types == "categorical"]

  skew <- function(x) {
    x <- stats::na.omit(x)
    n <- length(x)
    if (n < 3) return(NA_real_)
    m <- mean(x); s <- stats::sd(x)
    if (is.na(s) || s == 0) return(NA_real_)
    (sum((x - m)^3) / n) / (s^3)
  }
  kurt <- function(x) {
    x <- stats::na.omit(x)
    n <- length(x)
    if (n < 4) return(NA_real_)
    m <- mean(x); s <- stats::sd(x)
    if (is.na(s) || s == 0) return(NA_real_)
    (sum((x - m)^4) / n) / (s^4) - 3
  }

  numeric_summary <- NULL
  outliers <- list()
  if (length(num_cols) > 0) {
    numeric_summary <- do.call(rbind, lapply(num_cols, function(cn) {
      x <- data[[cn]]
      qs <- stats::quantile(x, probs = c(.25, .5, .75), na.rm = TRUE)
      iqr <- qs[3] - qs[1]
      lo <- qs[1] - 1.5 * iqr
      hi <- qs[3] + 1.5 * iqr
      n_out <- sum(x < lo | x > hi, na.rm = TRUE)
      outliers[[cn]] <<- n_out
      data.frame(
        variable = cn,
        mean = mean(x, na.rm = TRUE),
        sd = stats::sd(x, na.rm = TRUE),
        min = min(x, na.rm = TRUE),
        q25 = qs[1], median = qs[2], q75 = qs[3],
        max = max(x, na.rm = TRUE),
        skewness = skew(x),
        kurtosis = kurt(x),
        n_outliers = n_out,
        stringsAsFactors = FALSE
      )
    }))
    rownames(numeric_summary) <- NULL
  }

  categorical_summary <- NULL
  if (length(cat_cols) > 0) {
    categorical_summary <- lapply(cat_cols, function(cn) {
      tab <- sort(table(data[[cn]]), decreasing = TRUE)
      list(
        variable = cn,
        n_levels = length(tab),
        top_levels = utils::head(tab, 5)
      )
    })
    names(categorical_summary) <- cat_cols
  }

  corr <- NULL
  if (length(num_cols) >= 2) {
    corr <- .try_step(
      stats::cor(data[num_cols], use = "pairwise.complete.obs"),
      label = "correlation matrix"
    )
  }

  out <- list(
    n_rows = nrow(data),
    n_cols = ncol(data),
    column_types = types,
    missing = data.frame(
      variable = names(data), n_missing = n_missing, pct_missing = pct_missing,
      row.names = NULL, stringsAsFactors = FALSE
    ),
    numeric_summary = numeric_summary,
    categorical_summary = categorical_summary,
    correlation = corr,
    numeric_vars = num_cols,
    categorical_vars = cat_cols,
    target = target
  )
  class(out) <- "AWEExplore"
  out
}

#' @export
print.AWEExplore <- function(x, ...) {
  cat("AWE Exploratory Summary\n")
  cat(sprintf("  Rows: %d | Columns: %d\n", x$n_rows, x$n_cols))
  cat(sprintf("  Numeric variables: %d | Categorical variables: %d\n",
              length(x$numeric_vars), length(x$categorical_vars)))
  miss <- x$missing[x$missing$n_missing > 0, ]
  if (nrow(miss) > 0) {
    cat("  Variables with missing values:\n")
    for (i in seq_len(nrow(miss))) {
      cat(sprintf("    - %s: %d (%.1f%%)\n", miss$variable[i], miss$n_missing[i], miss$pct_missing[i]))
    }
  } else {
    cat("  No missing values detected.\n")
  }
  if (!is.null(x$numeric_summary)) {
    cat("\n  Numeric summary:\n")
    print(round(x$numeric_summary[, setdiff(names(x$numeric_summary), "variable")], 3),
          row.names = x$numeric_summary$variable)
  }
  invisible(x)
}
