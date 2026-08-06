#' Export a cohort flow as Mermaid
#'
#' Cohort steps are rendered in their recorded order. Non-terminal branches
#' continue along `no`; a terminal decision is drawn after the final analysis
#' sample. The result may be returned as raw Mermaid or in a Markdown/Quarto
#' code fence.
#'
#' @param x `CohortFlow` object
#' @param direction Mermaid flow direction: top-to-bottom or left-to-right
#' @param finalLabel label for the final analysis sample
#' @param finalNote optional note for the final sample
#' @param showPercent logical; include percentages in count boxes
#' @param percentDigits number of decimal places for percentages
#' @param percentBasis denominator for percentages: current step or initial
#'   population
#' @param decimalMark,bigMark number-formatting marks
#' @param fence output wrapper: raw Mermaid, Quarto, or Markdown
#'
#' @return character scalar containing Mermaid source
#' @export
asMermaid <- function(x, direction = c("TB", "LR"),
                      finalLabel = "Analysis sample", finalNote = NULL,
                      showPercent = FALSE, percentDigits = 1L,
                      percentBasis = c("step", "initial"),
                      decimalMark = ".", bigMark = "'",
                      fence = c("none", "quarto", "markdown")) {
  .checkFlow(x)
  direction <- match.arg(direction)
  percentBasis <- match.arg(percentBasis)
  fence <- match.arg(fence)
  .validateDiagramArgs(finalLabel, finalNote, showPercent, percentDigits,
                       decimalMark, bigMark)

  out <- c(
    paste("flowchart", direction),
    "  classDef keep fill:#dff0d8,stroke:#86b875,color:#111;",
    "  classDef remove fill:#f8d7da,stroke:#d98282,color:#111;",
    "  classDef side fill:#eeeeee,stroke:#999999,color:#111;",
    "  classDef outcome fill:#dae8fc,stroke:#6c8ebf,color:#111;",
    "  classDef decision fill:#fff,stroke:#666,color:#111;"
  )

  start <- x$steps[[1L]]
  startPct <- .safePct(start$nRemaining, x$initialN)
  startText <- .nodeText(start$label, start$nRemaining, start$note,
                         startPct, showPercent, percentDigits,
                         decimalMark, bigMark)
  out <- c(out, sprintf('  S0["%s"]:::keep',
                        .mermaidEscape(startText)))
  previous <- "S0"
  finalAdded <- FALSE

  addFinal <- function(out, previous) {
    n <- nrow(x$data)
    denominator <- if (percentBasis == "step") n else x$initialN
    txt <- .nodeText(finalLabel, n, finalNote,
                     .safePct(n, denominator), showPercent,
                     percentDigits, decimalMark, bigMark)
    list(
      out = c(out, sprintf('  F0["%s"]:::keep', .mermaidEscape(txt)),
              sprintf("  %s --> F0", previous)),
      previous = "F0"
    )
  }

  if (length(x$steps) > 1L) {
    for (s in x$steps[-1L]) {
      if (s$type == "derive") next

      if (s$type == "decide" && !finalAdded) {
        added <- addFinal(out, previous)
        out <- added$out
        previous <- added$previous
        finalAdded <- TRUE
      }

      sid <- s$step
      did <- paste0("D", sid)
      den <- if (percentBasis == "step") s$nIn else x$initialN
      question <- .questionText(s$label,
                                if (s$type == "exclude") NULL else s$note)
      out <- c(out,
               sprintf('  %s{"%s"}:::decision', did,
                       .mermaidEscape(question)),
               sprintf("  %s --> %s", previous, did))

      if (s$type == "exclude") {
        yesId <- paste0("X", sid)
        noId <- paste0("R", sid)
        yesText <- .nodeText(
          "Excluded", s$nRemoved, s$note, .safePct(s$nRemoved, den),
          showPercent, percentDigits, decimalMark, bigMark
        )
        noText <- .nodeText(
          "Remaining", s$nRemaining, NULL,
          .safePct(s$nRemaining, den), showPercent, percentDigits,
          decimalMark, bigMark
        )
        out <- c(out,
                 sprintf('  %s["%s"]:::remove', yesId,
                         .mermaidEscape(yesText)),
                 sprintf('  %s["%s"]:::keep', noId,
                         .mermaidEscape(noText)),
                 sprintf("  %s -->|Yes| %s", did, yesId),
                 sprintf("  %s -->|No| %s", did, noId))
        previous <- noId
      } else {
        yesId <- paste0("Y", sid)
        noId <- paste0("N", sid)
        terminal <- isTRUE(s$terminal)
        nodeClass <- if (terminal) "outcome" else "side"
        noClass <- if (terminal) "outcome" else "keep"
        yesText <- .nodeText(
          s$yes, s$nYes, NULL, .safePct(s$nYes, den), showPercent,
          percentDigits, decimalMark, bigMark
        )
        noText <- .nodeText(
          s$no, s$nNo, NULL, .safePct(s$nNo, den), showPercent,
          percentDigits, decimalMark, bigMark
        )
        out <- c(out,
                 sprintf('  %s["%s"]:::%s', yesId,
                         .mermaidEscape(yesText), nodeClass),
                 sprintf('  %s["%s"]:::%s', noId,
                         .mermaidEscape(noText), noClass),
                 sprintf("  %s -->|Yes| %s", did, yesId),
                 sprintf("  %s -->|No| %s", did, noId))
        if (!terminal) previous <- noId
      }
    }
  }

  if (!finalAdded) {
    added <- addFinal(out, previous)
    out <- added$out
  }

  if (fence == "quarto") out <- c("```{mermaid}", out, "```")
  if (fence == "markdown") out <- c("```mermaid", out, "```")
  paste(out, collapse = "\n")
}

#' Write Mermaid output
#'
#' @inheritParams asMermaid
#' @param file output path
#' @param ... additional arguments passed to [asMermaid()]
#'
#' @return normalized output path, invisibly
#' @export
writeMermaid <- function(x, file, ...) {
  .writeUtf8(asMermaid(x, ...), file)
}
