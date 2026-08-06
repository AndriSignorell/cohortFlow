#' Create a cohort flow
#'
#' Creates a mutable cohort-flow object that stores the current study sample,
#' its initial state, all exclusion steps, derived variables, and decisions.
#' The returned object works with the base R pipe because each modifying
#' function returns the same object invisibly.
#'
#' @param data A data frame containing the initial study population.
#' @param label Character scalar used to label the initial population.
#' @param note Optional character vector with notes for the initial population.
#'   Multiple elements are displayed on separate lines.
#' @param id Optional character scalar naming an identifier column in `data`.
#'
#' @return An object of class `CohortFlow`.
#' @export
#'
#' @examples
#' fc <- cohort_flow(
#'   data.frame(id = 1:5, eligible = c(TRUE, TRUE, FALSE, TRUE, FALSE)),
#'   label = "Source population"
#' ) |>
#'   exclude(!eligible, label = "Not eligible")
cohort_flow <- function(data, label = "Initial sample", note = NULL, id = NULL) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }
  if (!is.null(id) &&
      (!is.character(id) || length(id) != 1L || !id %in% names(data))) {
    stop("`id` must name one column in `data`.", call. = FALSE)
  }

  x <- new.env(parent = emptyenv())
  x$data_initial <- data
  x$data <- data
  x$id <- id
  x$terminal <- FALSE
  x$history <- list()
  x$decisions <- list()
  x$log <- data.frame(
    step = 0L,
    type = "start",
    label = as.character(label),
    note = .note_text(note),
    criterion = NA_character_,
    n_in = nrow(data),
    n_event = NA_integer_,
    n_removed = 0L,
    n_remaining = nrow(data),
    pct_removed = 0,
    stringsAsFactors = FALSE
  )
  class(x) <- "CohortFlow"
  x
}

#' @rdname cohort_flow
#' @export
CohortFlow <- cohort_flow
