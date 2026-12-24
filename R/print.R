#' Print a cohort flow
#'
#' The column `nMissing` appears as soon as a step met missing values in its
#' condition; see [flowSteps()].
#'
#' @param x `CohortFlow` object
#' @param ... unused
#'
#' @return `x`, invisibly
#' @export
print.CohortFlow <- function(x, ...) {
  z <- flowSteps(x)
  events <- z[z$type != "derive",
              c("step", "type", "label", "nIn", "nEvent",
                "nMissing", "nRemoved", "nRemaining"), drop = FALSE]
  # Shown only when there is something to report.
  if (!any(events$nMissing > 0, na.rm = TRUE)) events$nMissing <- NULL
  cat("<CohortFlow>\n")
  print(events, row.names = FALSE)

  reasons <- flowReasons(x)
  if (nrow(reasons)) {
    cat("\nExclusion reasons:\n")
    print(reasons[c("step", "reason", "n")], row.names = FALSE)
  }
  derived <- z$label[z$type == "derive"]
  if (length(derived)) {
    cat("\nDerived variables: ", paste(derived, collapse = ", "), "\n",
        sep = "")
  }
  if (isTRUE(x$terminal)) cat("\nFlow closed by a terminal decision.\n")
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
  z <- flowSteps(object)
  z$cumulativeRemoved <- object$initialN - z$nRemaining
  z$cumulativeRemovedPct <- if (object$initialN > 0L) {
    100 * z$cumulativeRemoved / object$initialN
  } else {
    rep(NA_real_, nrow(z))
  }
  z
}

#' Attrition table for reporting
#'
#' @param x `CohortFlow` object
#' @param showPercent logical; add a percentage column
#' @param percentDigits number of decimal places for percentages
#' @param percentBasis denominator for percentages: the number entering the
#'   step, or the initial population
#' @param decimalMark,bigMark number-formatting marks
#' @param labels label set from [flowLabels()]
#' @param format logical; return formatted character columns instead of numbers
#'
#' @details
#' A compact attrition table with one row per cohort-changing step, in the
#' layout journals expect. Derivations are omitted, and steps that removed
#' nothing keep their row so that the criterion remains documented.
#'
#' @return data frame with one row per cohort-changing step and the columns
#'   `step`, `type`, `label`, `nIn`, `nRemoved` and `nRemaining`, followed by
#'   `pctRemoved` and `pctRemaining` if `showPercent = TRUE` and by `reasons` if
#'   the flow contains [excludeReasons()] steps
#' @export
#'
#' @examples
#' fc <- cohortFlow(data.frame(age = c(12, 22, 35))) |>
#'   exclude(age < 18, label = "Younger than 18 years")
#' attritionTable(fc)
attritionTable <- function(x, showPercent = TRUE,
                                      percentDigits = 1L,
                                      percentBasis = c("step", "initial"),
                                      decimalMark = ".", bigMark = "'",
                                      labels = NULL, format = FALSE) {
  percentBasis <- match.arg(percentBasis)
  .checkFlag(showPercent, "showPercent")
  .checkFlag(format, "format")
  .checkWholeNumber(percentDigits, "percentDigits")
  labels <- .checkLabels(labels)

  z <- flowSteps(x)
  z <- z[z$type != "derive", , drop = FALSE]
  den <- if (percentBasis == "step") z$nIn else x$initialN
  out <- data.frame(
    step = z$step, type = z$type,
    label = vapply(x$steps[z$step + 1L], .stepLabel, character(1),
                   labels = labels),
    nIn = z$nIn, nRemoved = z$nRemoved, nRemaining = z$nRemaining,
    stringsAsFactors = FALSE
  )
  if (showPercent) {
    out$pctRemoved <- 100 * z$nRemoved / den
    out$pctRemaining <- 100 * z$nRemaining / den
    out$pctRemoved[!is.finite(den) | den <= 0] <- NA_real_
    out$pctRemaining[!is.finite(den) | den <= 0] <- NA_real_
  }
  reasons <- flowReasons(x)
  if (nrow(reasons)) {
    out$reasons <- vapply(out$step, function(s) {
      r <- reasons[reasons$step == s, , drop = FALSE]
      if (!nrow(r)) return(NA_character_)
      paste(sprintf("%s (%s%s)", r$reason, labels$count,
                    .formatN(r$n, bigMark)), collapse = "; ")
    }, character(1))
  }
  if (format) {
    for (nm in c("nIn", "nRemoved", "nRemaining")) {
      out[[nm]] <- .formatN(out[[nm]], bigMark)
    }
    for (nm in intersect(c("pctRemoved", "pctRemaining"), names(out))) {
      out[[nm]] <- .formatPct(out[[nm]], percentDigits, decimalMark)
    }
  }
  rownames(out) <- NULL
  out
}

#' Render a cohort flow in knitr
#'
#' Turns a flow object printed in a Quarto or R Markdown chunk into a diagram
#' rather than a table. Quarto documents with HTML output receive a Mermaid
#' cell; everywhere else, where Mermaid source would remain plain text, the flow
#' is drawn with the [plot()][plot.CohortFlow] method.
#'
#' Arguments for [asMermaid()] and the plot method are taken from the option
#' `cohortFlow.knitrArgs`, each of them receiving the ones it knows. knitr's own
#' chunk options are not forwarded.
#'
#' @param x `CohortFlow` object
#' @param options chunk options supplied by knitr, unused
#' @param ... unused
#'
#' @return object of class `knit_asis`; empty when the flow was plotted
#' @exportS3Method knitr::knit_print
#'
#' @examples
#' op <- options(cohortFlow.knitrArgs = list(style = "consort",
#'                                           showPercent = TRUE))
#' # ... flows printed in a chunk now use the CONSORT layout ...
#' options(op)
knit_print.CohortFlow <- function(x, options = NULL, ...) {
  args <- getOption("cohortFlow.knitrArgs", list())
  mermaidArgs <- setdiff(names(formals(asMermaid)), c("x", "fence"))
  plotArgs <- setdiff(names(formals(plot.CohortFlow)), c("x", "y", "..."))
  unknown <- setdiff(names(args), c(mermaidArgs, plotArgs))
  if (length(unknown)) {
    stop(sprintf("Unknown argument(s) in option `cohortFlow.knitrArgs`: %s.",
                 paste(unknown, collapse = ", ")), call. = FALSE)
  }

  if (.isQuartoHtml()) {
    args <- c(list(x = x, fence = "quarto"),
              args[names(args) %in% mermaidArgs])
    return(knitr::asis_output(paste0("\n", do.call(asMermaid, args), "\n")))
  }
  do.call(plot.CohortFlow, c(list(x = x), args[names(args) %in% plotArgs]))
  knitr::asis_output("")
}

.isQuartoHtml <- function() {
  !is.null(knitr::opts_knit$get("quarto.version")) && knitr::is_html_output()
}
