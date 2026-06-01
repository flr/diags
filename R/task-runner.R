#' Run a named list of diagnostic tasks sequentially
#'
#' Generic task runner: each task is a function \code{fn(ctx)}.
#'
#' @param ctx Context object passed to each task function.
#' @param registry Named list of tasks; each element has \code{fn}.
#' @param task_ids Character vector of task names to run.
#' @export
runDiagTasks <- function(ctx, registry, task_ids) {
  task_ids <- unique(trimws(task_ids))
  for (task_id in task_ids) {
    if (!task_id %in% names(registry)) {
      stop(
        "Unknown task: ", task_id,
        "\nAvailable: ", paste(names(registry), collapse = ", "),
        call. = FALSE
      )
    }
    t0 <- proc.time()[["elapsed"]]
    registry[[task_id]]$fn(ctx)
    if (is.list(ctx$results)) {
      ctx$results[[paste0("task.", task_id)]] <- list(
        ok = TRUE,
        seconds = proc.time()[["elapsed"]] - t0
      )
    }
  }
  invisible(ctx)
}
