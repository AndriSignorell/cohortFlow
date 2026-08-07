.addDecision <- function(x, expr, env, yes, no, label, note, na, terminal,
                         outcome) {
  .checkOpen(x)
  .checkCharacterScalar(yes, "yes")
  .checkCharacterScalar(no, "no")
  if (identical(yes, no)) {
    stop("`yes` and `no` must have different labels.", call. = FALSE)
  }
  if (is.null(label)) label <- .captureExpr(expr)
  .checkCharacterScalar(label, "label")
  note <- .checkNote(note)
  if (!is.null(outcome)) {
    .checkCharacterScalar(outcome, "outcome")
    if (identical(outcome, ".data")) {
      stop("`.data` is reserved and cannot be used as an outcome column.",
           call. = FALSE)
    }
    if (!is.null(x$id) && identical(outcome, x$id)) {
      stop("The identifier column cannot be used as an outcome column.",
           call. = FALSE)
    }
    if (outcome %in% names(x$data)) {
      stop(sprintf("Column `%s` already exists and would be overwritten.",
                   outcome), call. = FALSE)
    }
  }

  idx <- .logicalIndex(expr, x$data, env, na)
  n <- length(idx)
  nYes <- sum(idx)
  nNo <- sum(!idx)
  pctYes <- .safePct(nYes, n)
  pctNo <- .safePct(nNo, n)

  step <- .newStep(
    step = length(x$steps), type = if (terminal) "decide" else "branch",
    label = label, note = note,
    criterion = .captureExpr(expr), nIn = n, nEvent = nYes,
    nRemoved = if (terminal) 0L else nYes,
    nRemaining = if (terminal) n else nNo,
    pctEvent = pctYes, pctRemoved = if (terminal) 0 else pctYes,
    yes = yes, no = no, nYes = nYes, nNo = nNo,
    pctYes = pctYes, pctNo = pctNo, terminal = terminal,
    eventOnYes = TRUE, idsEvent = .eventIds(x, idx)
  )

  mid <- x$data
  if (!is.null(outcome)) {
    mid[[outcome]] <- factor(ifelse(idx, yes, no), levels = c(yes, no))
  }
  newData <- if (terminal) mid else mid[!idx, , drop = FALSE]

  x <- .addStep(x, step, newData, idx, mid = mid, addedCols = outcome)
  if (terminal) x$terminal <- TRUE
  x
}

#' Add a non-terminal side branch
#'
#' @param x `CohortFlow` object
#' @param condition unquoted logical expression evaluated in the current study
#'   sample; the pronoun `.data` refers to the whole data frame
#' @param yes,no character labels for the true and false outcomes
#' @param label character scalar describing the decision; by default, the
#'   captured condition is used
#' @param note optional character vector with notes for the decision
#' @param na assignment of missing values: no, yes, or error
#' @details
#' Records a binary split and continues the active cohort along the `no` path.
#' Observations on the `yes` path leave the active cohort, so later steps are
#' evaluated only among observations assigned to `no`; use [flowExcluded()] to
#' recover them. There is no `outcome` argument, because the retained sample
#' would carry a constant column.
#'
#' @return updated `CohortFlow` object
#' @export
#'
#' @examples
#' cohortFlow(data.frame(arm = c("A", "A", "B"))) |>
#'   branch(arm == "B", yes = "Arm B", no = "Arm A")
branch <- function(x, condition, yes, no, label = NULL, note = NULL,
                              na = c("no", "yes", "error")) {
  if (missing(condition)) {
    stop("`condition` is required.", call. = FALSE)
  }
  .addDecision(x, substitute(condition), parent.frame(), yes, no, label,
               note, match.arg(na), terminal = FALSE, outcome = NULL)
}

#' Add a terminal decision
#'
#' @param x `CohortFlow` object
#' @inheritParams branch
#' @param outcome optional name of a new column holding the outcome labels
#'
#' @details
#' Records a final binary classification. Both outcomes are terminal, and no
#' later cohort steps can be appended. Unlike [branch()], no observations leave
#' the study sample, so `outcome` gives access to the classification of every
#' remaining observation.
#'
#' @return updated `CohortFlow` object
#' @export
#'
#' @examples
#' fc <- cohortFlow(data.frame(score = c(.2, .8))) |>
#'   decide(score > .5, yes = "Positive", no = "Negative",
#'          label = "Score above threshold", outcome = "result")
#' flowData(fc)
decide <- function(x, condition, yes, no, label = NULL, note = NULL,
                              na = c("no", "yes", "error"),
                   outcome = NULL) {
  if (missing(condition)) {
    stop("`condition` is required.", call. = FALSE)
  }
  .addDecision(x, substitute(condition), parent.frame(), yes, no, label,
               note, match.arg(na), terminal = TRUE, outcome = outcome)
}
