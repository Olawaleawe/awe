#' Save/load an AWE object to/from disk
#'
#' Thin, discoverable wrappers around \code{saveRDS()}/\code{readRDS()} for
#' persisting any \code{awe}, \code{AWEModel}, \code{AWEWrapper}, or other
#' AWE object between R sessions.
#'
#' @param x an AWE object to save
#' @param file path to write to / read from (\code{.rds} recommended)
#' @return \code{awe_save()}: invisibly, \code{file}. \code{awe_load()}: the
#'   restored object.
#' @export
#' @examples
#' m <- awe_model(mtcars, target = "mpg", k = 3)
#' f <- tempfile(fileext = ".rds")
#' awe_save(m, f)
#' m2 <- awe_load(f)
#' identical(m$best_name, m2$best_name)
awe_save <- function(x, file) {
  saveRDS(x, file)
  invisible(file)
}

#' @rdname awe_save
#' @export
awe_load <- function(file) {
  readRDS(file)
}
