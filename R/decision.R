.addDecision <- function(x, expr, env, yes, no, label, note, na, terminal) {
  .checkOpen(x)
  .checkCharacterScalar(yes, "yes")
  .checkCharacterScalar(no, "no")
  if (identical(yes, no)) {
    stop("`yes` and `no` must have different labels.", call. = FALSE)
  }
  if (is.null(label)) label <- .captureExpr(expr)
  .checkCharacterScalar(label, "label")
  note <- .noteText(note)

  idx <- .logicalIndex(expr, x$data, env, na)
  n <- length(idx)
  nYes <- sum(idx)
  nNo <- sum(!idx)
  pctYes <- .safePct(nYes, n)
  pctNo <- .safePct(nNo, n)
  type <- if (terminal) "decide" else "branch"

  step <- .newStep(
    step = length(x$steps), type = type, label = label, note = note,
    criterion = .captureExpr(expr), nIn = n, nEvent = nYes,
    nRemoved = if (terminal) 0L else nYes,
    nRemaining = if (terminal) n else nNo,
    pctEvent = pctYes, pctRemoved = if (terminal) 0 else pctYes,
    yes = yes, no = no, nYes = nYes, nNo = nNo,
    pctYes = pctYes, pctNo = pctNo, terminal = terminal,
    idsEvent = .eventIds(x, idx)
  )

  if (!terminal) x$data <- x$data[!idx, , drop = FALSE]
  x$steps[[length(x$steps) + 1L]] <- step
  if (terminal) x$terminal <- TRUE
  invisible(x)
}

#' Add a non-terminal side branch
#'
#' Records a binary split and continues the active cohort along the `no` path.
#' Observations on the `yes` path leave the active cohort, so later steps are
#' evaluated only among observations assigned to `no`.
#'
#' @param x `CohortFlow` object
#' @param condition unquoted logical expression evaluated in the current study
#'   sample
#' @param yes,no character labels for the true and false outcomes
#' @param label character scalar describing the decision; by default, the
#'   captured condition is used
#' @param note optional character vector with notes for the decision
#' @param na assignment of missing values: no, yes, or error
#'
#' @return updated `CohortFlow` object, invisibly
#' @export
branch <- function(x, condition, yes, no, label = NULL, note = NULL,
                   na = c("no", "yes", "error")) {
  if (missing(condition)) {
    stop("`condition` is required.", call. = FALSE)
  }
  .addDecision(x, substitute(condition), parent.frame(), yes, no, label,
               note, match.arg(na), terminal = FALSE)
}

#' Add a terminal decision
#'
#' Records a final binary classification. Both outcomes are terminal, and no
#' later cohort steps can be appended.
#'
#' @inheritParams branch
#'
#' @return updated `CohortFlow` object, invisibly
#' @export
#'
#' @examples
#' fc <- cohortFlow(data.frame(score = c(.2, .8))) |>
#'   decide(score > .5, yes = "Positive", no = "Negative",
#'          label = "Score above threshold")
decide <- function(x, condition, yes, no, label = NULL, note = NULL,
                   na = c("no", "yes", "error")) {
  if (missing(condition)) {
    stop("`condition` is required.", call. = FALSE)
  }
  .addDecision(x, substitute(condition), parent.frame(), yes, no, label,
               note, match.arg(na), terminal = TRUE)
}
