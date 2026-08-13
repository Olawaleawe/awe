#' Turn an AWE analysis into a plain-language narrative
#'
#' Automatically drafts an executive summary, key findings, and
#' recommendations from the exploratory summary, model leaderboard,
#' explainer, and evaluation components of an \code{awe} analysis.
#'
#' @param x an \code{awe} object (from \code{awe()})
#' @return an object of class \code{AWEStory}, and invisibly its text
#' @export
awe_story <- function(x) {
  stopifnot(inherits(x, "awe"))

  ex <- x$explore
  mo <- x$model
  ev <- x$evaluation
  xp <- x$explainer

  summary_txt <- sprintf(
    "The data set contains %d observations across %d variables (%d numeric, %d categorical). %s",
    ex$n_rows, ex$n_cols, length(ex$numeric_vars), length(ex$categorical_vars),
    if (any(ex$missing$n_missing > 0))
      sprintf("%d variable(s) had missing values, which were imputed automatically.",
              sum(ex$missing$n_missing > 0))
    else "No missing values were detected."
  )

  findings <- character(0)
  findings <- c(findings, sprintf(
    "Among %d candidate models evaluated for '%s' (%s target), '%s' performed best with a cross-validated %s of %.4f.",
    nrow(mo$leaderboard), mo$target, mo$target_type, mo$best_name,
    mo$leaderboard$metric[1], mo$leaderboard$mean_score[which(mo$leaderboard$model == mo$best_name)]
  ))
  if (!is.null(xp)) {
    top_var <- xp$importance$variable[1]
    findings <- c(findings, sprintf(
      "The single most influential predictor of '%s' is '%s', based on permutation importance.",
      mo$target, top_var
    ))
  }
  if (!is.null(ev)) {
    if (ev$target_type == "continuous") {
      findings <- c(findings, sprintf(
        "On held-out test data the model explains %.1f%% of the variance in '%s' (R2 = %.3f, RMSE = %.3f).",
        100 * ev$metrics$R2, mo$target, ev$metrics$R2, ev$metrics$RMSE
      ))
    } else {
      findings <- c(findings, sprintf(
        "On held-out test data the model reaches %.1f%% accuracy for '%s' (macro-F1 = %.3f).",
        100 * ev$metrics$accuracy, mo$target, ev$metrics$macro_f1
      ))
    }
  }

  recs <- c(
    sprintf("Prioritise '%s' as the recommended production model given its cross-validated performance.", mo$best_name),
    if (!is.null(xp)) sprintf("Focus data-collection and intervention efforts on '%s', the top driver identified.", xp$importance$variable[1]) else NULL,
    "Validate findings on new/unseen data before deployment, and monitor performance drift over time."
  )

  limitations <- c(
    "Model selection was limited to the candidate learners available in this environment.",
    "Explanations (permutation importance, PDP) are approximate and depend on the chosen sample.",
    "Causal claims should not be drawn from associative model output alone."
  )

  text <- paste(
    "## Executive Summary\n", summary_txt, "\n\n",
    "## Key Findings\n", paste("-", findings, collapse = "\n"), "\n\n",
    "## Recommendations\n", paste("-", recs, collapse = "\n"), "\n\n",
    "## Limitations\n", paste("-", limitations, collapse = "\n"), "\n",
    sep = ""
  )

  out <- list(
    summary = summary_txt, findings = findings, recommendations = recs,
    limitations = limitations, text = text
  )
  class(out) <- "AWEStory"
  out
}

#' @export
print.AWEStory <- function(x, ...) {
  cat(x$text)
  invisible(x)
}
