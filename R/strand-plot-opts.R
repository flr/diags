#' Production-function plot options from study config
#' @export
productionPlotOpts <- function(cfg, which = c("scenarios", "profile")) {
  which <- match.arg(which)
  base <- list(
    xlim = NULL,
    ylim = NULL,
    show_trajectories = NULL,
    trajectory_yield_scale = 1,
    width = NULL,
    height = NULL
  )
  plots <- cfg$plots
  if (is.null(plots)) {
    return(base)
  }
  pf <- plots$production_functions
  if (is.null(pf)) {
    return(base)
  }
  opts <- pf[[which]]
  if (is.null(opts)) {
    return(base)
  }
  utils::modifyList(base, opts)
}

#' Kobe phase plot options from study config
#' @export
kobePlotOpts <- function(cfg, which = c("scenarios", "profile")) {
  which <- match.arg(which)
  base <- list(
    xlim = c(0, 2.5),
    ylim = c(0, 2.5),
    show_trajectories = TRUE,
    show_equilibrium = TRUE,
    facet_scales = "fixed",
    trajectory_linewidth = 0.8,
    trajectory_colour = "grey25",
    width = NULL,
    height = NULL
  )
  plots <- cfg$plots
  if (is.null(plots)) {
    return(base)
  }
  kb <- plots$kobe
  if (is.null(kb)) {
    return(base)
  }
  opts <- kb[[which]]
  if (is.null(opts)) {
    return(base)
  }
  utils::modifyList(base, opts)
}
