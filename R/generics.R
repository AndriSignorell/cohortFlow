# Every verb is a generic. The names are short and generic enough that plain
# functions would mask, or be masked by, unrelated packages.

#' Exclude observations from a cohort flow
#'
#' Evaluates an exclusion condition against the current study sample, removes
#' matching rows, and records the criterion and resulting counts. Missing
#' conditions may be kept, removed, or treated as an error.
#'
#' @param x `CohortFlow` object
#' @param ... arguments passed to methods
#'
#' @return updated `CohortFlow` object
#' @export
exclude <- function(x, ...) UseMethod("exclude")

#' Restrict a cohort flow to observations meeting a criterion
#'
#' The inclusion counterpart of [exclude()]. Rows for which `condition` is not
#' `TRUE` leave the cohort. Missing values are handled explicitly rather than
#' by negating the condition, because `include(!is.na(x))` and
#' `exclude(is.na(x))` differ once `NA` enters the criterion itself.
#'
#' @param x `CohortFlow` object
#' @param ... arguments passed to methods
#'
#' @return updated `CohortFlow` object
#' @export
include <- function(x, ...) UseMethod("include")

#' Exclude observations with an itemised list of reasons
#'
#' @param x `CohortFlow` object
#' @param ... arguments passed to methods
#'
#' @return updated `CohortFlow` object
#' @export
excludeReasons <- function(x, ...) UseMethod("excludeReasons")

#' Derive variables in the current study sample
#'
#' @param x `CohortFlow` object
#' @param ... arguments passed to methods
#'
#' @return updated `CohortFlow` object
#' @export
derive <- function(x, ...) UseMethod("derive")

#' Add a non-terminal side branch
#'
#' @param x `CohortFlow` object
#' @param ... arguments passed to methods
#'
#' @return updated `CohortFlow` object
#' @export
branch <- function(x, ...) UseMethod("branch")

#' Add a terminal decision
#'
#' @param x `CohortFlow` object
#' @param ... arguments passed to methods
#'
#' @return updated `CohortFlow` object
#' @export
decide <- function(x, ...) UseMethod("decide")

#' Link the cohort to a second data source
#'
#' @param x `CohortFlow` object
#' @param ... arguments passed to methods
#'
#' @return updated `CohortFlow` object
#' @export
linkStep <- function(x, ...) UseMethod("linkStep")

#' Draw a random subsample
#'
#' @param x `CohortFlow` object
#' @param ... arguments passed to methods
#'
#' @return updated `CohortFlow` object
#' @export
takeSample <- function(x, ...) UseMethod("takeSample")

#' Undo the most recent steps
#'
#' @param x `CohortFlow` object
#' @param ... arguments passed to methods
#'
#' @return updated `CohortFlow` object
#' @export
undo <- function(x, ...) UseMethod("undo")

#' Attrition table for reporting
#'
#' @param x `CohortFlow` object
#' @param ... arguments passed to methods
#'
#' @return data frame with one row per cohort step
#' @export
attritionTable <- function(x, ...) UseMethod("attritionTable")
