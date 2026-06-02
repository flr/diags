#' Display label for a scenario id using optional study register
#' @export
scenarioDisplayLabel <- function(id, scenario_register = NULL) {
  reg <- scenario_register
  if (!is.null(reg) && is.data.frame(reg) && NROW(reg) &&
      "id" %in% names(reg) && "label" %in% names(reg)) {
    hit <- match(id, reg$id)
    if (!is.na(hit)) {
      return(reg$label[[hit]])
    }
  }
  id <- gsub("^scenario([0-9]+)$", "Scenario \\1", id, ignore.case = TRUE)
  gsub("Scenario-", "Scenario ", id)
}

#' @export
scenarioLabels <- function(scenarios, scenario_register = NULL) {
  vapply(
    scenarios,
    scenarioDisplayLabel,
    character(1L),
    scenario_register = scenario_register,
    USE.NAMES = FALSE
  )
}

#' Relabel curveSS \code{id} columns using a study scenario register
#' @export
relabelPeIds <- function(pe, scenario_register = NULL) {
  relabel <- function(df) {
    if (!is.data.frame(df) || !"id" %in% names(df)) {
      return(df)
    }
    df$id <- vapply(
      df$id,
      scenarioDisplayLabel,
      character(1L),
      scenario_register = scenario_register,
      USE.NAMES = FALSE
    )
    df
  }
  lapply(pe, relabel)
}
