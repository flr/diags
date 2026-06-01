#' Write long-running job status JSON or RDS
#'
#' @param root Job root directory.
#' @param status Status label.
#' @param extra Named list merged into payload.
#' @export
writeLongrunStatus <- function(root, status, extra = list()) {
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  payload <- c(
    list(status = status, updated = format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    extra
  )
  path_json <- file.path(root, "status.json")
  path_rds <- file.path(root, "status.rds")
  if (requireNamespace("jsonlite", quietly = TRUE)) {
    jsonlite::write_json(payload, path_json, auto_unbox = TRUE, pretty = TRUE)
  } else {
    saveRDS(payload, path_rds)
  }
  invisible(payload)
}

#' Read long-running job status
#'
#' @param root Job root directory.
#' @export
readLongrunStatus <- function(root) {
  path_json <- file.path(root, "status.json")
  path_rds <- file.path(root, "status.rds")
  if (file.exists(path_json) && requireNamespace("jsonlite", quietly = TRUE)) {
    return(jsonlite::fromJSON(path_json, simplifyVector = TRUE))
  }
  if (file.exists(path_rds)) {
    return(readRDS(path_rds))
  }
  NULL
}
