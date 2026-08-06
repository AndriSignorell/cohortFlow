#' Exclude observations from a cohort flow
#'
#' Evaluates an exclusion condition against the current study sample, removes
#' matching rows, and records counts, percentages, criterion text, and notes.
#'
#' @param x A `CohortFlow` object.
#' @param condition An unquoted logical expression evaluated in the current
#'   study sample. `TRUE` identifies observations to remove.
#' @param label Character scalar describing the exclusion criterion.
#' @param note Optional character vector with notes for the step.
#' @param na How missing values in `condition` are handled: keep them, remove
#'   them, or raise an error.
#'
#' @return `x`, invisibly, allowing use with `|>`.
#' @export
#'
#' @examples
#' fc <- cohort_flow(data.frame(age = c(12, 22, 35))) |>
#'   exclude(age < 18, label = "Younger than 18 years")
exclude <- function(x, condition, label = deparse(substitute(condition)),
                    note = NULL, na = c("keep", "remove", "error")) {
  .check_open(x)
  na <- match.arg(na)
  expr <- substitute(condition)
  idx <- .logical_index(expr, x$data, parent.frame(), na)
  n_in <- nrow(x$data)
  n_removed <- sum(idx)
  x$data <- x$data[!idx, , drop = FALSE]
  x$log <- rbind(x$log, data.frame(
    step = nrow(x$log), type = "exclude", label = as.character(label),
    note = .note_text(note), criterion = .capture_expr(expr), n_in = n_in,
    n_event = n_removed, n_removed = n_removed,
    n_remaining = nrow(x$data),
    pct_removed = if (n_in) 100 * n_removed / n_in else NA_real_,
    stringsAsFactors = FALSE
  ))
  invisible(x)
}
