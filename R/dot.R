#' Export a cohort flow as Graphviz DOT
#'
#' DOT is the cheapest route to a publication-quality figure: it is rendered by
#' `DiagrammeR::grViz()`, by Quarto's `dot` engine, or by the `dot` command
#' line tool without any additional software.
#'
#' @inheritParams asMermaid
#' @param graphName name of the DOT digraph
#' @param fontName font used for node labels
#'
#' @return character scalar containing DOT source
#' @export
#'
#' @examples
#' fc <- cohortFlow(data.frame(age = c(12, 22, 35))) |>
#'   exclude(age < 18, label = "Younger than 18 years")
#' cat(asDot(fc))
asDot <- function(x, finalLabel = NULL, finalNote = NULL, showPercent = FALSE,
                  percentDigits = 1L, percentBasis = c("step", "initial"),
                  decimalMark = ".", bigMark = "'", labels = NULL,
                  style = c("diamond", "consort"),
                  finalNode = c("auto", "always", "never"),
                  showReasons = TRUE, graphName = "cohortFlow",
                  fontName = "Helvetica") {
  .checkFlow(x)
  .checkCharacterScalar(graphName, "graphName")
  .checkCharacterScalar(fontName, "fontName")
  opts <- .diagramOptions(finalLabel, finalNote, showPercent, percentDigits,
                          match.arg(percentBasis), decimalMark, bigMark,
                          labels, match.arg(style), match.arg(finalNode),
                          showReasons)
  g <- .flowGraph(x, opts)

  fill <- c(keep = "#d5e8d4", final = "#d5e8d4", remove = "#f8cecc",
            side = "#eeeeee", outcome = "#dae8fc", decision = "#ffffff")
  stroke <- c(keep = "#82b366", final = "#82b366", remove = "#b85450",
              side = "#999999", outcome = "#6c8ebf", decision = "#666666")

  out <- c(
    sprintf('digraph "%s" {', .dotEscape(graphName)),
    "  rankdir = TB;",
    sprintf('  node [shape = box, style = "filled,rounded", fontname = "%s", fontsize = 10];',
            .dotEscape(fontName)),
    sprintf('  edge [fontname = "%s", fontsize = 9];', .dotEscape(fontName))
  )
  for (n in g$nodes) {
    shape <- if (n$kind == "diamond") "diamond" else "box"
    nodeStyle <- if (n$kind == "diamond") "filled" else "filled,rounded"
    out <- c(out, sprintf(
      '  "%s" [label = "%s", shape = %s, style = "%s", fillcolor = "%s", color = "%s"];',
      .dotEscape(n$id), .dotLabel(n$text), shape, nodeStyle,
      fill[[n$class]], stroke[[n$class]]
    ))
  }
  for (edge in g$edges) {
    out <- c(out, sprintf(
      '  "%s" -> "%s"%s;', .dotEscape(edge$from), .dotEscape(edge$to),
      if (nzchar(edge$label)) sprintf(' [label = "%s"]',
                                      .dotEscape(edge$label)) else ""
    ))
  }
  # Keep every side box on the same rank as the step it belongs to.
  byRow <- split(vapply(g$nodes, function(n) n$id, character(1)),
                 vapply(g$nodes, function(n) n$row, numeric(1)))
  for (ids in byRow) {
    if (length(ids) > 1L) {
      out <- c(out, sprintf("  { rank = same; %s }",
                            paste0('"', .dotEscape(ids), '";',
                                   collapse = " ")))
    }
  }
  paste(c(out, "}"), collapse = "\n")
}

# Itemised boxes are left-justified, all others centred. "\\l" terminates a line
# rather than separating two, so the last line needs one as well.
.dotLabel <- function(text) {
  if (!grepl("\n- ", text, fixed = TRUE)) return(.dotEscape(text))
  paste0(.dotEscape(text, eol = "\\l"), "\\l")
}

#' Write a Graphviz DOT file
#'
#' @inheritParams asDot
#' @param file output path; `.dot` is added when missing
#' @param ... additional arguments passed to [asDot()]
#'
#' @return normalized output path, invisibly
#' @export
writeDot <- function(x, file, ...) {
  .checkCharacterScalar(file, "file")
  if (!grepl("[.](dot|gv)$", file, ignore.case = TRUE)) {
    file <- paste0(file, ".dot")
  }
  .writeUtf8(asDot(x, ...), file)
}
