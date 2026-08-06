#' Print a cohort flow
#'
#' @param x `CohortFlow` object
#' @param ... unused
#'
#' @return `x`, invisibly
#' @export
print.CohortFlow <- function(x, ...) {
  .checkFlow(x)
  z <- flowSteps(x)
  events <- z[z$type != "derive",
              c("step", "type", "label", "nIn", "nEvent",
                "nRemoved", "nRemaining"), drop = FALSE]
  cat("<CohortFlow>\n")
  print(events, row.names = FALSE)

  derived <- z$label[z$type == "derive"]
  if (length(derived)) {
    cat("\nDerived variables: ", paste(derived, collapse = ", "), "\n",
        sep = "")
  }
  invisible(x)
}

#' Summarize a cohort flow
#'
#' @param object `CohortFlow` object
#' @param ... unused
#'
#' @return chronological audit trail with cumulative exclusions added
#' @export
summary.CohortFlow <- function(object, ...) {
  .checkFlow(object)
  z <- flowSteps(object)
  z$cumulativeRemoved <- object$initialN - z$nRemaining
  z$cumulativeRemovedPct <- if (object$initialN > 0L) {
    100 * z$cumulativeRemoved / object$initialN
  } else {
    rep(NA_real_, nrow(z))
  }
  z
}
