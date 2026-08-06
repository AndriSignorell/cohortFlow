.mxCell <- function(id, value = "", style = "", vertex = FALSE,
                    edge = FALSE, parent = "1", source = NULL, target = NULL,
                    x = NULL, y = NULL, width = NULL, height = NULL) {
  attrs <- c(
    sprintf('id="%s"', .xmlEscape(id)),
    if (nzchar(value)) sprintf('value="%s"', .xmlEscape(value)),
    if (nzchar(style)) sprintf('style="%s"', .xmlEscape(style)),
    if (vertex) 'vertex="1"',
    if (edge) 'edge="1"',
    sprintf('parent="%s"', .xmlEscape(parent)),
    if (!is.null(source)) sprintf('source="%s"', .xmlEscape(source)),
    if (!is.null(target)) sprintf('target="%s"', .xmlEscape(target))
  )
  attrs <- attrs[!vapply(attrs, is.null, logical(1))]
  geometry <- if (vertex) {
    sprintf(
      '<mxGeometry x="%s" y="%s" width="%s" height="%s" as="geometry"/>',
      x, y, width, height
    )
  } else if (edge) {
    '<mxGeometry relative="1" as="geometry"/>'
  } else {
    ""
  }
  sprintf("      <mxCell %s>%s</mxCell>",
          paste(attrs, collapse = " "), geometry)
}

#' Export a cohort flow to draw.io XML
#'
#' Creates an editable diagrams.net document in chronological step order.
#' Exclusions and non-terminal `yes` outcomes leave the main path horizontally;
#' the remaining `no` path continues vertically. Terminal outcomes use neutral,
#' matching colours.
#'
#' @param x `CohortFlow` object
#' @param finalLabel label for the final analysis sample
#' @param finalNote optional note for the final sample
#' @param showPercent logical; include percentages in count boxes
#' @param percentDigits number of decimal places for percentages
#' @param percentBasis denominator for percentages: current step or initial
#'   population
#' @param decimalMark,bigMark number-formatting marks
#' @param pageName name of the draw.io page
#' @param xMain,xSide horizontal coordinates of the main and side paths
#' @param yStart,verticalGap initial vertical coordinate and step spacing
#' @param boxWidth,boxHeight dimensions of main-path boxes
#' @param diamondWidth,diamondHeight dimensions of decision diamonds
#' @param sideWidth,sideHeight dimensions of side-path boxes
#'
#' @return character scalar containing UTF-8 draw.io XML
#' @export
asDrawio <- function(x, finalLabel = "Analysis sample", finalNote = NULL,
                     showPercent = FALSE, percentDigits = 1L,
                     percentBasis = c("step", "initial"),
                     decimalMark = ".", bigMark = "'",
                     pageName = "Cohort flow", xMain = 120, xSide = 500,
                     yStart = 40, verticalGap = 170,
                     boxWidth = 260, boxHeight = 85,
                     diamondWidth = 260, diamondHeight = 110,
                     sideWidth = 280, sideHeight = 105) {
  .checkFlow(x)
  percentBasis <- match.arg(percentBasis)
  .validateDiagramArgs(finalLabel, finalNote, showPercent, percentDigits,
                       decimalMark, bigMark)
  .checkCharacterScalar(pageName, "pageName")
  for (arg in c("xMain", "xSide", "yStart")) {
    .checkNumber(get(arg), arg)
  }
  for (arg in c("verticalGap", "boxWidth", "boxHeight", "diamondWidth",
                "diamondHeight", "sideWidth", "sideHeight")) {
    .checkNumber(get(arg), arg, positive = TRUE)
  }

  green <- paste0(
    "rounded=1;whiteSpace=wrap;html=1;fillColor=#d5e8d4;",
    "strokeColor=#82b366;fontSize=13;"
  )
  red <- paste0(
    "rounded=1;whiteSpace=wrap;html=1;fillColor=#f8cecc;",
    "strokeColor=#b85450;fontSize=13;"
  )
  grey <- paste0(
    "rounded=1;whiteSpace=wrap;html=1;fillColor=#eeeeee;",
    "strokeColor=#999999;fontSize=13;"
  )
  blue <- paste0(
    "rounded=1;whiteSpace=wrap;html=1;fillColor=#dae8fc;",
    "strokeColor=#6c8ebf;fontSize=13;"
  )
  diamond <- paste0(
    "rhombus;whiteSpace=wrap;html=1;fillColor=#ffffff;",
    "strokeColor=#666666;fontSize=13;"
  )
  down <- paste0(
    "edgeStyle=orthogonalEdgeStyle;rounded=0;html=1;endArrow=block;",
    "endFill=1;exitX=0.5;exitY=1;entryX=0.5;entryY=0;"
  )
  right <- paste0(
    "edgeStyle=orthogonalEdgeStyle;rounded=0;html=1;endArrow=block;",
    "endFill=1;exitX=1;exitY=0.5;entryX=0;entryY=0.5;"
  )

  cells <- c('      <mxCell id="0"/>',
             '      <mxCell id="1" parent="0"/>')
  y <- yStart
  eid <- 0L
  start <- x$steps[[1L]]
  startText <- .nodeText(
    start$label, start$nRemaining, start$note,
    .safePct(start$nRemaining, x$initialN), showPercent,
    percentDigits, decimalMark, bigMark
  )
  cells <- c(
    cells,
    .mxCell("start", startText, paste0(green, "fontStyle=1;"),
            vertex = TRUE, x = xMain, y = y,
            width = boxWidth, height = boxHeight)
  )
  previous <- "start"
  finalAdded <- FALSE

  addFinal <- function(cells, y, previous, eid) {
    y <- y + verticalGap
    n <- nrow(x$data)
    denominator <- if (percentBasis == "step") n else x$initialN
    text <- .nodeText(
      finalLabel, n, finalNote, .safePct(n, denominator), showPercent,
      percentDigits, decimalMark, bigMark
    )
    cells <- c(
      cells,
      .mxCell("analysis_sample", text, paste0(green, "fontStyle=1;"),
              vertex = TRUE, x = xMain, y = y,
              width = boxWidth, height = boxHeight)
    )
    eid <- eid + 1L
    cells <- c(
      cells,
      .mxCell(paste0("edge_", eid), style = down, edge = TRUE,
              source = previous, target = "analysis_sample")
    )
    list(cells = cells, y = y, previous = "analysis_sample", eid = eid)
  }

  if (length(x$steps) > 1L) {
    for (s in x$steps[-1L]) {
      if (s$type == "derive") next

      if (s$type == "decide" && !finalAdded) {
        added <- addFinal(cells, y, previous, eid)
        cells <- added$cells
        y <- added$y
        previous <- added$previous
        eid <- added$eid
        finalAdded <- TRUE
      }

      y <- y + verticalGap
      sid <- s$step
      did <- paste0("decision_", sid)
      den <- if (percentBasis == "step") s$nIn else x$initialN
      question <- .questionText(s$label,
                                if (s$type == "exclude") NULL else s$note)
      cells <- c(
        cells,
        .mxCell(did, question, diamond, vertex = TRUE,
                x = xMain, y = y, width = diamondWidth,
                height = diamondHeight)
      )
      eid <- eid + 1L
      cells <- c(
        cells,
        .mxCell(paste0("edge_", eid), style = down, edge = TRUE,
                source = previous, target = did)
      )

      if (s$type == "exclude") {
        yesId <- paste0("excluded_", sid)
        noId <- paste0("remaining_", sid)
        yesText <- .nodeText(
          "Excluded", s$nRemoved, s$note, .safePct(s$nRemoved, den),
          showPercent, percentDigits, decimalMark, bigMark
        )
        noText <- .nodeText(
          "Remaining", s$nRemaining, NULL,
          .safePct(s$nRemaining, den), showPercent, percentDigits,
          decimalMark, bigMark
        )
        yesStyle <- red
        noStyle <- green
      } else {
        yesId <- paste0("yes_", sid)
        noId <- paste0("no_", sid)
        yesText <- .nodeText(
          s$yes, s$nYes, NULL, .safePct(s$nYes, den), showPercent,
          percentDigits, decimalMark, bigMark
        )
        noText <- .nodeText(
          s$no, s$nNo, NULL, .safePct(s$nNo, den), showPercent,
          percentDigits, decimalMark, bigMark
        )
        yesStyle <- if (isTRUE(s$terminal)) blue else grey
        noStyle <- if (isTRUE(s$terminal)) blue else green
      }

      cells <- c(
        cells,
        .mxCell(yesId, yesText, yesStyle, vertex = TRUE,
                x = xSide, y = y + 3, width = sideWidth,
                height = sideHeight)
      )
      eid <- eid + 1L
      cells <- c(
        cells,
        .mxCell(paste0("edge_", eid), "Yes", right, edge = TRUE,
                source = did, target = yesId)
      )

      y <- y + verticalGap
      cells <- c(
        cells,
        .mxCell(noId, noText, noStyle, vertex = TRUE,
                x = xMain, y = y, width = boxWidth, height = boxHeight)
      )
      eid <- eid + 1L
      cells <- c(
        cells,
        .mxCell(paste0("edge_", eid), "No", down, edge = TRUE,
                source = did, target = noId)
      )
      if (!isTRUE(s$terminal)) previous <- noId
    }
  }

  if (!finalAdded) {
    added <- addFinal(cells, y, previous, eid)
    cells <- added$cells
  }

  graphOpen <- paste0(
    '<mxGraphModel dx="1200" dy="800" grid="1" gridSize="10" ',
    'guides="1" tooltips="1" connect="1" arrows="1" fold="1" ',
    'page="1" pageScale="1" pageWidth="1169" pageHeight="1654" ',
    'math="0" shadow="0">'
  )
  graph <- paste(
    c(
      graphOpen,
      "  <root>", cells, "  </root>", "</mxGraphModel>"
    ),
    collapse = "\n"
  )
  enc2utf8(paste0(
    '<?xml version="1.0" encoding="UTF-8"?>\n',
    '<mxfile host="app.diagrams.net">\n',
    '  <diagram id="cohort-flow" name="', .xmlEscape(pageName), '">\n',
    graph, '\n  </diagram>\n</mxfile>\n'
  ))
}

#' Write a draw.io file
#'
#' @inheritParams asDrawio
#' @param file output path; `.drawio` is added when missing
#' @param ... additional arguments passed to [asDrawio()]
#'
#' @return normalized output path, invisibly
#' @export
writeDrawio <- function(x, file, ...) {
  .checkCharacterScalar(file, "file")
  if (!grepl("[.]drawio$", file, ignore.case = TRUE)) {
    file <- paste0(file, ".drawio")
  }
  .writeUtf8(asDrawio(x, ...), file)
}
