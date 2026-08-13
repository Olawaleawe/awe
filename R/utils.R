#' @importFrom stats predict density
#' @noRd
NULL

# These names are only ever used inside ggplot2::aes()/after_stat() calls as
# non-standard-evaluation column references, never as real global variables
# or function calls; declaring them here just silences a benign R CMD check
# NOTE.
utils::globalVariables(c(
  ".data", "count", "level", "proportion", "density",
  "fpr", "tpr", "Freq", "resid_val", "fitted_val", "theoretical", "sample_q",
  "model", "iteration", "prediction", "obs_index", "value"
))

#' AWE colour palette and ggplot2 theme
#'
#' A small, consistent visual identity used across every plotting function
#' in the package: a deep-green/gold palette (\code{awe_palette()}) and a
#' clean \pkg{ggplot2} theme (\code{theme_awe()}) built on
#' \code{theme_minimal()} with refined gridlines, spacing, and typography.
#' Both are exported so users can reuse them in their own \pkg{ggplot2}
#' plots.
#'
#' @param n number of colours requested (recycled if larger than the base
#'   palette)
#' @return \code{awe_palette()}: a character vector of hex colours.
#'   \code{theme_awe()}: a \code{ggplot2} theme object.
#' @export
#' @examples
#' awe_palette(3)
awe_palette <- function(n = 6) {
  base <- c("#1a3a2a", "#c8a84b", "#7a8b7f", "#8c3b3b", "#2f6690", "#a97155",
            "#4f7942", "#d9c290")
  if (n <= length(base)) return(base[seq_len(n)])
  grDevices::colorRampPalette(base)(n)
}

#' @rdname awe_palette
#' @param base_size base font size passed to \code{ggplot2::theme_minimal()}
#' @export
theme_awe <- function(base_size = 11) {
  if (!.has_pkg("ggplot2")) stop("theme_awe() requires the 'ggplot2' package.")
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", colour = "#1a3a2a", size = ggplot2::rel(1.15)),
      plot.subtitle = ggplot2::element_text(colour = "#4a4a4a", size = ggplot2::rel(0.9)),
      plot.caption = ggplot2::element_text(colour = "#7a8b7f", size = ggplot2::rel(0.75)),
      axis.title = ggplot2::element_text(colour = "#2b2b2b"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "grey92", linewidth = 0.4),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(0.85)),
      strip.text = ggplot2::element_text(face = "bold", colour = "#1a3a2a")
    )
}

#' Check whether a suggested package is installed
#' @param pkg character package name
#' @return logical
#' @keywords internal
#' @noRd
.has_pkg <- function(pkg) {
  requireNamespace(pkg, quietly = TRUE)
}

#' Detect the analytical type of a target/column
#'
#' @param x a vector
#' @return one of "binary", "multiclass", "continuous"
#' @keywords internal
#' @noRd
.detect_target_type <- function(x) {
  if (is.character(x)) x <- as.factor(x)
  if (is.logical(x)) x <- as.factor(x)
  if (is.factor(x)) {
    return(if (nlevels(droplevels(x)) <= 2) "binary" else "multiclass")
  }
  if (is.numeric(x)) {
    ux <- unique(stats::na.omit(x))
    if (length(ux) <= 2 && all(ux %in% c(0, 1))) return("binary")
    return("continuous")
  }
  "multiclass"
}

#' Classify every column of a data frame as numeric, categorical, or datetime
#' @param data data.frame
#' @keywords internal
#' @noRd
.column_types <- function(data) {
  vapply(data, function(col) {
    if (inherits(col, c("Date", "POSIXct", "POSIXt"))) return("datetime")
    if (is.numeric(col) || is.integer(col)) return("numeric")
    if (is.factor(col) || is.character(col) || is.logical(col)) return("categorical")
    "other"
  }, character(1))
}

#' Simple k-fold index generator
#' @keywords internal
#' @noRd
.make_folds <- function(n, k = 5, seed = 42) {
  set.seed(seed)
  folds <- sample(rep(seq_len(k), length.out = n))
  folds
}

#' Print a labelled section header to the console
#' @keywords internal
#' @noRd
.section <- function(title) {
  cat("\n== ", title, " ==\n", sep = "")
}

#' Safe wrapper that never lets a plot or model failure kill the whole pipeline
#' @keywords internal
#' @noRd
.try_step <- function(expr, on_fail = NULL, label = "step") {
  res <- tryCatch(expr, error = function(e) {
    message(sprintf("[awe] %s skipped: %s", label, conditionMessage(e)))
    on_fail
  })
  res
}

#' Rank-based AUC (Mann-Whitney U / Wilcoxon statistic), no dependency
#' @keywords internal
#' @noRd
.auc <- function(scores, labels_pos) {
  ok <- !is.na(scores) & !is.na(labels_pos)
  scores <- scores[ok]; labels_pos <- labels_pos[ok]
  n1 <- sum(labels_pos); n0 <- sum(!labels_pos)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  r <- rank(scores)
  (sum(r[labels_pos]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

#' Return a numeric "score" for the positive class from a wrapper's
#' predictions, used by plot_roc()/AUC. Falls back to 0/1 hard predictions
#' when the underlying engine offers no probabilities.
#' @keywords internal
#' @noRd
.positive_class_score <- function(wrapper, newdata, positive = NULL) {
  target <- wrapper$target
  levs <- levels(as.factor(wrapper$data[[target]]))
  positive <- positive %||% levs[length(levs)]
  prob_fn <- wrapper$predict_prob_fn
  if (!is.null(prob_fn)) {
    p <- tryCatch(prob_fn(wrapper$model, newdata), error = function(e) NULL)
    if (!is.null(p) && positive %in% colnames(p)) return(list(score = p[, positive], positive = positive))
  }
  pred <- wrapper$predict_fn(wrapper$model, newdata, wrapper$target_type)
  list(score = as.numeric(as.character(pred) == positive), positive = positive)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
