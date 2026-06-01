#' Parallel lapply with future.apply fallback
#'
#' Framework-agnostic helper for batch diagnostic jobs.
#'
#' @param x Vector to iterate over.
#' @param fun Function applied to each element.
#' @param parallel Use parallel workers when length(x) > 1.
#' @param workers Maximum workers (default detectCores - 2).
#' @export
parallelLapply <- function(x, fun, parallel = TRUE, workers = NULL) {
  if (isTRUE(parallel) && length(x) > 1L) {
    nw <- workers
    if (is.null(nw)) {
      nw <- max(1L, parallel::detectCores(logical = TRUE) - 2L)
    }
    nw <- min(as.integer(nw), length(x))
    if (nw > 1L && requireNamespace("future.apply", quietly = TRUE) &&
        requireNamespace("future", quietly = TRUE)) {
      old <- future::plan(future::multisession, workers = nw)
      on.exit(future::plan(old), add = TRUE)
      return(future.apply::future_lapply(x, fun))
    }
  }
  lapply(x, fun)
}
