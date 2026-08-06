#' Exclude observations from a cohort flow
#'
#' Evaluates an exclusion condition against the current study sample, removes
#' matching rows, and records the criterion and resulting counts. Missing
#' conditions may be kept, removed, or treated as an error.
#'
#' @param x `CohortFlow` object
#' @param condition unquoted logical expression evaluated in the current study
#'   sample; `TRUE` identifies observations to remove
#' @param label character scalar describing the exclusion criterion; by default,
#'   the captured condition is used
#' @param note optional character vector with notes for the step
#' @param na handling of missing values in `condition`: keep, remove, or error
#'
#' @return updated `CohortFlow` object, invisibly
#' @export
#'
#' @examples
#' fc <- cohortFlow(data.frame(age = c(12, 22, 35))) |>
#'   exclude(age < 18, label = "Younger than 18 years")
exclude <- function(x, condition, label = NULL, note = NULL,
                    na = c("keep", "remove", "error")) {
  .checkOpen(x)
  if (missing(condition)) {
    stop("`condition` is required.", call. = FALSE)
  }
  na <- match.arg(na)
  expr <- substitute(condition)
  if (is.null(label)) label <- .captureExpr(expr)
  .checkCharacterScalar(label, "label")
  note <- .noteText(note)

  idx <- .logicalIndex(expr, x$data, parent.frame(), na)
  nIn <- nrow(x$data)
  nRemoved <- sum(idx)
  newData <- x$data[!idx, , drop = FALSE]
  step <- .newStep(
    step = length(x$steps), type = "exclude", label = label, note = note,
    criterion = .captureExpr(expr), nIn = nIn, nEvent = nRemoved,
    nRemoved = nRemoved, nRemaining = nrow(newData),
    pctEvent = .safePct(nRemoved, nIn),
    pctRemoved = .safePct(nRemoved, nIn),
    idsEvent = .eventIds(x, idx)
  )

  x$data <- newData
  x$steps[[length(x$steps) + 1L]] <- step
  invisible(x)
}
