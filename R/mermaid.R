#' Export a cohort flow as Mermaid
#'
#' Cohort steps are rendered in their recorded order. Non-terminal branches
#' continue along `no`; a terminal decision is drawn after the final analysis
#' sample. The result may be returned as raw Mermaid or in a Markdown/Quarto
#' code fence.
#'
#' @param x `CohortFlow` object
#' @param direction Mermaid flow direction
#' @param finalLabel label for the final analysis sample; defaults to the entry
#'   in `labels`
#' @param finalNote optional note for the final sample
#' @param showPercent logical; include percentages in count boxes
#' @param percentDigits number of decimal places for percentages
#' @param percentBasis denominator for percentages: the number entering the
#'   step, or the initial population
#' @param decimalMark,bigMark number-formatting marks
#' @param labels label set from [flowLabels()]
#' @param style `"diamond"` draws a decision diamond per step, `"consort"`
#'   omits them and tees the exclusion boxes off the main arrow; the step label
#'   then moves into the boxes: next to the event for exclusions, into the
#'   remaining-box for steps that select who stays ([include()], [linkStep()],
#'   [takeSample()])
#' @param finalNode whether the analysis-sample box is drawn: `"auto"` reuses
#'   the last remaining-box, or keeps a last box that already names the cohort
#'   (such as a branch outcome) unless `finalLabel` or `finalNote` is given;
#'   `"always"` adds a separate box, `"never"` omits it
#' @param showReasons logical; itemise the reasons of [excludeReasons()]
#' @param fence output wrapper: raw Mermaid, Quarto, or Markdown
#'
#' @return character scalar containing Mermaid source
#' @export
#'
#' @examples
#' fc <- cohortFlow(data.frame(age = c(12, 22, 35))) |>
#'   exclude(age < 18, label = "Younger than 18 years")
#' cat(asMermaid(fc))
asMermaid <- function(x, direction = c("TB", "LR", "BT", "RL"),
                      finalLabel = NULL, finalNote = NULL,
                      showPercent = FALSE, percentDigits = 1L,
                      percentBasis = c("step", "initial"),
                      decimalMark = ".", bigMark = "'", labels = NULL,
                      style = c("diamond", "consort"),
                      finalNode = c("auto", "always", "never"),
                      showReasons = TRUE,
                      fence = c("none", "quarto", "markdown")) {
  .checkFlow(x)
  direction <- match.arg(direction)
  fence <- match.arg(fence)
  opts <- .diagramOptions(finalLabel, finalNote, showPercent, percentDigits,
                          match.arg(percentBasis), decimalMark, bigMark,
                          labels, match.arg(style), match.arg(finalNode),
                          showReasons)
  g <- .flowGraph(x, opts)

  out <- c(
    paste("flowchart", direction),
    "  classDef keep fill:#dff0d8,stroke:#86b875,color:#111;",
    "  classDef final fill:#dff0d8,stroke:#86b875,color:#111,font-weight:bold;",
    "  classDef remove fill:#f8d7da,stroke:#d98282,color:#111;",
    "  classDef side fill:#eeeeee,stroke:#999999,color:#111;",
    "  classDef outcome fill:#dae8fc,stroke:#6c8ebf,color:#111;",
    "  classDef decision fill:#fff,stroke:#666,color:#111;"
  )

  for (n in g$nodes) {
    shape <- if (n$kind == "diamond") c('{"', '"}') else c('["', '"]')
    out <- c(out, sprintf("  %s%s%s%s:::%s", .mermaidId(n$id), shape[1L],
                          .mermaidEscape(n$text), shape[2L], n$class))
  }
  for (edge in g$edges) {
    out <- c(out, if (nzchar(edge$label)) {
      sprintf("  %s -->|\"%s\"| %s", .mermaidId(edge$from),
              .mermaidEscape(edge$label), .mermaidId(edge$to))
    } else {
      sprintf("  %s --> %s", .mermaidId(edge$from), .mermaidId(edge$to))
    })
  }

  if (fence == "quarto") out <- c("```{mermaid}", out, "```")
  if (fence == "markdown") out <- c("```mermaid", out, "```")
  paste(out, collapse = "\n")
}

.mermaidId <- function(id) gsub("[^A-Za-z0-9_]", "_", id)

#' Write Mermaid output
#'
#' @inheritParams asMermaid
#' @param file output path; `.mmd` is added when no extension is present
#' @param ... additional arguments passed to [asMermaid()]
#'
#' @return normalized output path, invisibly
#' @export
writeMermaid <- function(x, file, ...) {
  .checkCharacterScalar(file, "file")
  if (!grepl("[.][A-Za-z0-9]+$", file)) file <- paste0(file, ".mmd")
  .writeUtf8(asMermaid(x, ...), file)
}
