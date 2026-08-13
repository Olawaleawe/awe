#' Variable importance
#'
#' A \pkg{caret}-style \code{varImp()} generic. Uses each engine's native
#' importance measure when available (e.g. \code{$variable.importance} for
#' \code{rpart}, \code{importance()} for \code{randomForest}, absolute
#' t-values for \code{lm}/\code{glm}), and falls back to permutation
#' importance (\code{\link{awe_explain}}) for any other model type.
#'
#' @param object model or wrapper object
#' @param ... additional arguments passed to methods
#' @return a data.frame with columns \code{variable} and \code{importance},
#'   sorted descending
#' @export
varImp <- function(object, ...) UseMethod("varImp")

#' @export
#' @rdname varImp
varImp.AWEWrapper <- function(object, ...) {
  model <- object$model
  imp <- NULL

  if (inherits(model, "rpart") && !is.null(model$variable.importance)) {
    vi <- model$variable.importance
    imp <- data.frame(variable = names(vi), importance = as.numeric(vi), stringsAsFactors = FALSE)
  } else if (inherits(model, "randomForest")) {
    imp <- tryCatch({
      vi <- randomForest::importance(model)
      data.frame(variable = rownames(vi), importance = as.numeric(vi[, 1]), stringsAsFactors = FALSE)
    }, error = function(e) NULL)
  } else if (inherits(model, c("lm", "glm"))) {
    imp <- tryCatch({
      co <- summary(model)$coefficients
      co <- co[rownames(co) != "(Intercept)", , drop = FALSE]
      tcol <- intersect(c("t value", "z value"), colnames(co))[1]
      data.frame(variable = rownames(co), importance = abs(co[, tcol]), stringsAsFactors = FALSE)
    }, error = function(e) NULL)
  }

  if (is.null(imp)) {
    ex <- awe_explain(object, ...)
    imp <- ex$importance
  }

  imp <- imp[order(-imp$importance), ]
  rownames(imp) <- NULL
  class(imp) <- c("AWEVarImp", "data.frame")
  imp
}

#' @export
#' @rdname varImp
varImp.awe <- function(object, ...) varImp(object$wrapper, ...)

#' @export
print.AWEVarImp <- function(x, ...) {
  cat("Variable importance:\n")
  print.data.frame(x, row.names = FALSE)
  invisible(x)
}

#' @export
plot.AWEVarImp <- function(x, top_n = 15, ...) {
  df <- utils::head(x, top_n)
  if (.has_pkg("ggplot2")) {
    df$variable <- factor(df$variable, levels = rev(df$variable))
    gg <- ggplot2::ggplot(df, ggplot2::aes(x = .data$variable, y = .data$importance)) +
      ggplot2::geom_col(fill = "#1a3a2a", width = 0.7) +
      ggplot2::coord_flip() +
      ggplot2::labs(title = "Variable Importance", x = NULL, y = "Importance") +
      theme_awe()
    return(gg)
  }
  graphics::barplot(rev(df$importance), names.arg = rev(df$variable), horiz = TRUE, las = 1,
                     col = "#1a3a2a", border = NA, main = "Variable Importance")
  invisible(df)
}
