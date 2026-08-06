#' Extract the current cohort data
#' @param x A `CohortFlow` object.
#' @return A data frame.
#' @export
flow_data <- function(x) { .check_flow(x); x$data }

#' Extract the cohort-flow log
#' @param x A `CohortFlow` object.
#' @return A data frame with one row per recorded flow step.
#' @export
flow_log <- function(x) { .check_flow(x); x$log }

#' Extract recorded decisions
#' @param x A `CohortFlow` object.
#' @return A list containing branch and terminal-decision metadata.
#' @export
flow_decisions <- function(x) { .check_flow(x); x$decisions }
