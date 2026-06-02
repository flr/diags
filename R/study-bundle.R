#' Resolve generic appendix R directory (shared core vs local paper repo)
#'
#' Paper repos set \code{DIAG_APPENDIX_CORE} to the path containing shared
#' \code{appendices/R} (e.g. \code{scrs-papers/3diags/appendices}). Local
#' \code{appendix_dir} still holds \code{studies/}, LaTeX, figures, and configs.
#'
#' @param appendix_dir Local appendix directory for this paper repo.
#' @export
appendixCoreDir <- function(appendix_dir) {
  core <- Sys.getenv("DIAG_APPENDIX_CORE", unset = "")
  if (nzchar(core)) {
    return(normalizePath(core, winslash = "/", mustWork = TRUE))
  }
  normalizePath(appendix_dir, winslash = "/", mustWork = TRUE)
}

#' Path to a study spec file
#' @export
studySpecPath <- function(study_id, appendix_dir) {
  appendix_dir <- normalizePath(appendix_dir, winslash = "/", mustWork = TRUE)
  file.path(appendix_dir, "studies", paste0(study_id, ".R"))
}

#' List study ids under \code{appendix_dir/studies}
#' @export
listStudies <- function(appendix_dir) {
  appendix_dir <- normalizePath(appendix_dir, winslash = "/", mustWork = TRUE)
  files <- list.files(
    file.path(appendix_dir, "studies"),
    pattern = "^[A-Za-z0-9_-]+\\.R$",
    full.names = FALSE
  )
  sub("\\.R$", "", files[files != "_template.R"])
}

#' Load a study bundle exporting \code{study_spec()}
#' @export
loadStudySpec <- function(study_id, appendix_dir, default_study_id = NULL) {
  study_id <- study_id %||% default_study_id %||% Sys.getenv("DIAG_STUDY", unset = "")
  if (!nzchar(study_id)) {
    stop("study_id is required (DIAG_STUDY or argument).", call. = FALSE)
  }
  if (is.null(appendix_dir)) {
    appendix_dir <- normalizePath("appendices", winslash = "/", mustWork = FALSE)
    if (!dir.exists(appendix_dir)) {
      appendix_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
    }
  } else {
    appendix_dir <- normalizePath(appendix_dir, winslash = "/", mustWork = TRUE)
  }
  path <- studySpecPath(study_id, appendix_dir)
  if (!file.exists(path)) {
    stop(
      "Study spec not found: ", path,
      "\nAvailable: ", paste(listStudies(appendix_dir), collapse = ", "),
      call. = FALSE
    )
  }
  env <- new.env(parent = baseenv())
  source(path, local = env)
  if (!exists("study_spec", envir = env, inherits = FALSE)) {
    stop("Study file must define study_spec(): ", path, call. = FALSE)
  }
  spec <- env$study_spec()
  if (is.null(spec$study_id)) {
    spec$study_id <- study_id
  }
  spec
}

#' @export
normalizeStudyPath <- function(path, project_dir, appendix_dir) {
  if (is.null(path) || !nzchar(path)) {
    return(NULL)
  }
  if (grepl("^[A-Za-z]:[/\\\\]|^/", path)) {
    return(normalizePath(path, winslash = "/", mustWork = FALSE))
  }
  normalizePath(
    file.path(project_dir, path),
    winslash = "/",
    mustWork = FALSE
  )
}

#' Convert a study spec list to runtime config
#' @export
studySpecToConfig <- function(
  spec,
  appendix_dir,
  overrides = list(),
  default_assessment_base = NULL
) {
  appendix_dir <- normalizePath(appendix_dir, winslash = "/", mustWork = TRUE)
  project_dir <- normalizePath(
    file.path(appendix_dir, ".."),
    winslash = "/",
    mustWork = TRUE
  )

  assessment_base <- normalizeStudyPath(
    spec$paths$assessment_base %||% spec$paths$ss_base,
    project_dir,
    appendix_dir
  )
  if (is.null(assessment_base) || !nzchar(assessment_base)) {
    assessment_base <- default_assessment_base %||% ""
  }
  if (nzchar(Sys.getenv("DIAG_SS_BASE", unset = ""))) {
    assessment_base <- Sys.getenv("DIAG_SS_BASE")
  }

  data_dir <- spec$paths$data_dir
  if (is.null(data_dir) || !nzchar(data_dir)) {
    data_dir <- file.path(appendix_dir, "data")
  } else {
    data_dir <- normalizeStudyPath(data_dir, project_dir, appendix_dir)
  }

  pe_dir <- normalizeStudyPath(spec$paths$pe_dir, project_dir, appendix_dir)

  strict_val <- tolower(Sys.getenv("DIAG_STRICT_ERRORS", unset = "true"))
  strict_errors <- strict_val %in% c("1", "true", "yes")

  cfg <- list(
    study_id = spec$study_id,
    study_label = spec$label %||% spec$study_id,
    backend = spec$backend %||% "ss3",
    assessment_id = spec$assessment_id %||% spec$study_id,
    model_class = spec$model$class %||% "SS3",
    ss_version = spec$model$version %||% "3.30",
    project_dir = project_dir,
    appendix_dir = appendix_dir,
    data_dir = data_dir,
    ss_base = assessment_base,
    assessment_base = assessment_base,
    scenarios = as.character(spec$scenarios$ids),
    reference_scenario = spec$scenarios$reference,
    retro_scenarios = as.character(spec$scenarios$retrospective),
    scenario_register = spec$scenarios$register,
    capabilities = spec$capabilities %||% list(),
    jobs = spec$jobs %||% list(),
    paper_figures = as.character(spec$paper_figures %||% character(0)),
    plots = spec$plots %||% list(),
    profile_import_from = spec$jobs$likelihood_profiles$import_from %||% NULL,
    profile_scenario = spec$jobs$likelihood_profiles$scenario %||% spec$scenarios$reference,
    cv_scenario = spec$jobs$crossvalidation$scenario %||% spec$scenarios$reference,
    run_code = FALSE,
    launch_profiles = FALSE,
    strict_errors = strict_errors,
    pe_ss3_sma_dir = pe_dir
  )

  utils::modifyList(cfg, overrides)
}

#' @export
buildCaseStudyConfig <- function(
  appendix_dir = NULL,
  study_id = NULL,
  overrides = list(),
  default_study_id = NULL,
  default_assessment_base = NULL
) {
  if (is.null(appendix_dir)) {
    appendix_dir <- normalizePath("appendices", winslash = "/", mustWork = FALSE)
    if (!dir.exists(appendix_dir)) {
      appendix_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
    }
  }
  sid <- study_id %||% default_study_id
  spec <- loadStudySpec(sid, appendix_dir, default_study_id = default_study_id)
  studySpecToConfig(
    spec,
    appendix_dir,
    overrides = overrides,
    default_assessment_base = default_assessment_base
  )
}

#' @export
hasCapability <- function(cfg, capability) {
  caps <- cfg$capabilities
  if (is.null(caps) || is.null(caps[[capability]])) {
    return(TRUE)
  }
  isTRUE(caps[[capability]])
}

#' @export
requireCapability <- function(cfg, capability, message = NULL) {
  if (hasCapability(cfg, capability)) {
    return(invisible(TRUE))
  }
  msg <- message %||% paste0("Capability '", capability, "' is disabled for study ", cfg$study_id)
  if (isTRUE(cfg$strict_errors)) {
    stop(msg, call. = FALSE)
  }
  FALSE
}
