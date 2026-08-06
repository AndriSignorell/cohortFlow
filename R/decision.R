.add_decision <- function(x, expr, env, yes, no, label, note, na, terminal) {
  .check_open(x)
  idx <- .logical_index(expr, x$data, env, na)
  d <- list(
    step = nrow(x$log), type = if (terminal) "decide" else "branch",
    label = as.character(label), note = .note_text(note),
    criterion = .capture_expr(expr), yes = as.character(yes),
    no = as.character(no), n_yes = sum(idx), n_no = sum(!idx),
    n = length(idx), pct_yes = 100 * mean(idx), pct_no = 100 * mean(!idx),
    terminal = terminal
  )
  x$decisions[[length(x$decisions) + 1L]] <- d
  x$log <- rbind(x$log, data.frame(
    step = nrow(x$log), type = d$type, label = d$label, note = d$note,
    criterion = d$criterion, n_in = d$n, n_event = d$n_yes,
    n_removed = 0L, n_remaining = d$n, pct_removed = 0,
    stringsAsFactors = FALSE
  ))
  if (terminal) x$terminal <- TRUE
  invisible(x)
}

#' Add a non-terminal branch
#'
#' Records a binary split without removing observations. A branch may be
#' followed by further recorded steps; the current linear exporter continues
#' along the `no` path.
#'
#' @param x A `CohortFlow` object.
#' @param condition An unquoted logical expression evaluated in the current
#'   study sample.
#' @param yes,no Labels for the true and false outcomes.
#' @param label Character scalar describing the decision.
#' @param note Optional character vector with notes for the decision.
#' @param na How missing values are assigned: to `no`, to `yes`, or as an error.
#'
#' @return `x`, invisibly, allowing use with `|>`.
#' @export
branch <- function(x, condition, yes, no,
                   label = deparse(substitute(condition)), note = NULL,
                   na = c("no", "yes", "error")) {
  .add_decision(x, substitute(condition), parent.frame(), yes, no, label,
                note, match.arg(na), terminal = FALSE)
}

#' Add a terminal decision
#'
#' Records a final binary classification. Once a terminal decision has been
#' added, no later cohort steps can be appended.
#'
#' @inheritParams branch
#'
#' @return `x`, invisibly, allowing use with `|>`.
#' @export
#'
#' @examples
#' fc <- cohort_flow(data.frame(score = c(.2, .8))) |>
#'   decide(score > .5, yes = "Positive", no = "Negative",
#'          label = "Score above threshold")
decide <- function(x, condition, yes, no,
                   label = deparse(substitute(condition)), note = NULL,
                   na = c("no", "yes", "error")) {
  .add_decision(x, substitute(condition), parent.frame(), yes, no, label,
                note, match.arg(na), terminal = TRUE)
}
