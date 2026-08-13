#' Compare cross-validated leaderboards across multiple AWE runs
#'
#' Stacks the leaderboards of several \code{\link{awe_model}} (or
#' \code{\link{awe}}) results into one data.frame, tagged by run, so
#' different feature sets, preprocessing choices, or target definitions can
#' be compared side by side. See \code{\link{plot.AWECompare}} for a grouped
#' comparison chart.
#'
#' @param ... two or more \code{AWEModel} or \code{awe} objects, or a single
#'   (optionally named) list of such objects
#' @param labels optional character vector of run labels (default:
#'   \code{names(...)} if supplied via a named list, else \code{"run1"},
#'   \code{"run2"}, ...)
#' @return an object of class \code{AWECompare}
#' @export
#' @examples
#' m1 <- awe_model(mtcars, target = "mpg", k = 3)
#' m2 <- awe_model(mtcars, target = "mpg", k = 3, models = c("linear_regression", "decision_tree"))
#' cmp <- awe_compare(full = m1, restricted = m2)
#' print(cmp)
awe_compare <- function(..., labels = NULL) {
  models <- list(...)
  if (length(models) == 1 && is.list(models[[1]]) &&
      !inherits(models[[1]], "AWEModel") && !inherits(models[[1]], "awe")) {
    models <- models[[1]]
  }
  if (is.null(labels)) labels <- names(models)
  if (is.null(labels) || any(labels == "")) labels <- paste0("run", seq_along(models))

  models <- lapply(models, function(m) if (inherits(m, "awe")) m$model else m)
  if (!all(vapply(models, inherits, logical(1), what = "AWEModel"))) {
    stop("awe_compare() expects AWEModel or awe objects.")
  }

  combined <- do.call(rbind, Map(function(m, lab) {
    df <- m$leaderboard
    df$run <- lab
    df
  }, models, labels))
  rownames(combined) <- NULL

  out <- list(leaderboard = combined, models = models, labels = labels)
  class(out) <- "AWECompare"
  out
}

#' @export
print.AWECompare <- function(x, ...) {
  cat(sprintf("AWE Comparison across %d run(s): %s\n", length(x$models), paste(x$labels, collapse = ", ")))
  print(x$leaderboard, row.names = FALSE)
  invisible(x)
}

#' Grouped bar chart comparing model leaderboards across runs
#' @param x an \code{AWECompare} object
#' @param ... unused
#' @export
plot.AWECompare <- function(x, ...) {
  df <- x$leaderboard
  if (.has_pkg("ggplot2")) {
    gg <- ggplot2::ggplot(df, ggplot2::aes(x = .data$model, y = .data$mean_score, fill = .data$run)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.65) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$mean_score - .data$sd_score,
                                           ymax = .data$mean_score + .data$sd_score),
                              position = ggplot2::position_dodge(width = 0.75), width = 0.2, colour = "grey30") +
      ggplot2::coord_flip() +
      ggplot2::scale_fill_manual(values = awe_palette(length(unique(df$run)))) +
      ggplot2::labs(title = "Model comparison across runs", x = NULL,
                    y = unique(df$metric)[1], fill = "Run") +
      theme_awe()
    return(gg)
  }
  runs <- unique(df$run)
  mods <- unique(df$model)
  mat <- matrix(NA_real_, nrow = length(runs), ncol = length(mods), dimnames = list(runs, mods))
  for (i in seq_len(nrow(df))) mat[df$run[i], df$model[i]] <- df$mean_score[i]
  graphics::barplot(mat, beside = TRUE, legend.text = TRUE, col = awe_palette(length(runs)),
                     main = "Model comparison across runs", las = 2)
  invisible(df)
}
