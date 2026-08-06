#' Extract the current cohort data
#'
#' @param x `CohortFlow` object
#'
#' @return current cohort as a data frame
#' @export
flowData <- function(x) {
  .checkFlow(x)
  x$data
}

#' Extract the chronological cohort-flow audit trail
#'
#' Derivations are included as steps but do not change cohort counts. When
#' `includeIds = TRUE` and an identifier was supplied to [cohortFlow()], the
#' list column `idsEvent` contains identifiers removed or assigned to `yes`.
#'
#' @param x `CohortFlow` object
#' @param includeIds logical; include event identifiers as a list column
#'
#' @return data frame with one row per recorded step
#' @export
flowSteps <- function(x, includeIds = FALSE) {
  .checkFlow(x)
  .checkFlag(includeIds, "includeIds")

  rows <- lapply(x$steps, function(s) {
    data.frame(
      step = s$step, type = s$type, label = s$label, note = s$note,
      criterion = s$criterion, nIn = s$nIn, nEvent = s$nEvent,
      nRemoved = s$nRemoved, nRemaining = s$nRemaining,
      pctEvent = s$pctEvent, pctRemoved = s$pctRemoved,
      yes = s$yes, no = s$no, nYes = s$nYes, nNo = s$nNo,
      pctYes = s$pctYes, pctNo = s$pctNo, terminal = s$terminal,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  if (includeIds) {
    out$idsEvent <- I(lapply(x$steps, function(s) s$idsEvent))
  }
  out
}
