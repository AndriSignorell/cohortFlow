#' Print a cohort flow
#' @param x A `CohortFlow` object.
#' @param ... Unused.
#' @return `x`, invisibly.
#' @export
print.CohortFlow <- function(x, ...) {
  cat("<CohortFlow>\n")
  z <- x$log[x$log$type %in% c("start", "exclude"),
             c("step", "label", "n_in", "n_removed", "n_remaining",
               "pct_removed"), drop = FALSE]
  print(z, row.names = FALSE)
  if (length(x$decisions)) {
    cat("\nDecisions:\n")
    for (d in x$decisions) {
      cat(sprintf("  %s: %s = %s; %s = %s%s\n", d$label,
                  d$yes, .format_n(d$n_yes), d$no, .format_n(d$n_no),
                  if (d$terminal) " [terminal]" else ""))
    }
  }
  invisible(x)
}

#' Summarize a cohort flow
#' @param object A `CohortFlow` object.
#' @param ... Unused.
#' @return The flow log with cumulative counts and percentages added.
#' @export
summary.CohortFlow <- function(object, ...) {
  z <- object$log
  z$cumulative_removed <- z$n_in[1L] - z$n_remaining
  z$cumulative_removed_pct <- 100 * z$cumulative_removed / z$n_in[1L]
  z
}
