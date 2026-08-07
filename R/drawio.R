.mxCell <- function(id, value = "", style = "", vertex = FALSE,
                    edge = FALSE, parent = "1", source = NULL, target = NULL,
                    x = NULL, y = NULL, width = NULL, height = NULL) {
  attrs <- c(
    sprintf('id="%s"', .xmlEscape(id)),
    if (nzchar(value)) sprintf('value="%s"', .mxText(value)),
    if (nzchar(style)) sprintf('style="%s"', .xmlEscape(style)),
    if (vertex) 'vertex="1"',
    if (edge) 'edge="1"',
    sprintf('parent="%s"', .xmlEscape(parent)),
    if (!is.null(source)) sprintf('source="%s"', .xmlEscape(source)),
    if (!is.null(target)) sprintf('target="%s"', .xmlEscape(target))
  )
  geometry <- if (vertex) {
    sprintf(
      '<mxGeometry x="%s" y="%s" width="%s" height="%s" as="geometry"/>',
      .formatCoord(x), .formatCoord(y), .formatCoord(width),
      .formatCoord(height)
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
#' the remaining `no` path continues vertically.
#'
#' @inheritParams asMermaid
#' @param pageName name of the draw.io page
#' @param xMain,xSide horizontal coordinates of the main and side paths
#' @param yStart,verticalGap initial vertical coordinate and step spacing
#' @param boxWidth,boxHeight dimensions of main-path boxes
#' @param diamondWidth,diamondHeight dimensions of decision diamonds
#' @param sideWidth,sideHeight dimensions of side-path boxes
#'
#' @return character scalar containing UTF-8 draw.io XML
#' @export
#'
#' @examples
#' fc <- cohortFlow(data.frame(age = c(12, 22, 35))) |>
#'   exclude(age < 18)
#' substr(asDrawio(fc), 1, 40)
asDrawio <- function(x, finalLabel = NULL, finalNote = NULL,
                     showPercent = FALSE, percentDigits = 1L,
                     percentBasis = c("step", "initial"),
                     decimalMark = ".", bigMark = "'", labels = NULL,
                     style = c("diamond", "consort"),
                     finalNode = c("auto", "always", "never"),
                     showReasons = TRUE,
                     pageName = "Cohort flow", xMain = 120, xSide = 500,
                     yStart = 40, verticalGap = 170,
                     boxWidth = 260, boxHeight = 85,
                     diamondWidth = 260, diamondHeight = 110,
                     sideWidth = 280, sideHeight = 105) {
  .checkFlow(x)
  opts <- .diagramOptions(finalLabel, finalNote, showPercent, percentDigits,
                          match.arg(percentBasis), decimalMark, bigMark,
                          labels, match.arg(style), match.arg(finalNode),
                          showReasons)
  .checkCharacterScalar(pageName, "pageName")
  .checkNumber(xMain, "xMain")
  .checkNumber(xSide, "xSide")
  .checkNumber(yStart, "yStart")
  .checkNumber(verticalGap, "verticalGap", positive = TRUE)
  .checkNumber(boxWidth, "boxWidth", positive = TRUE)
  .checkNumber(boxHeight, "boxHeight", positive = TRUE)
  .checkNumber(diamondWidth, "diamondWidth", positive = TRUE)
  .checkNumber(diamondHeight, "diamondHeight", positive = TRUE)
  .checkNumber(sideWidth, "sideWidth", positive = TRUE)
  .checkNumber(sideHeight, "sideHeight", positive = TRUE)

  g <- .flowGraph(x, opts)
  fill <- c(keep = "#d5e8d4", final = "#d5e8d4", remove = "#f8cecc",
            side = "#eeeeee", outcome = "#dae8fc", decision = "#ffffff")
  stroke <- c(keep = "#82b366", final = "#82b366", remove = "#b85450",
              side = "#999999", outcome = "#6c8ebf", decision = "#666666")
  down <- paste0(
    "edgeStyle=orthogonalEdgeStyle;rounded=0;html=1;endArrow=block;",
    "endFill=1;exitX=0.5;exitY=1;entryX=0.5;entryY=0;"
  )
  right <- paste0(
    "edgeStyle=orthogonalEdgeStyle;rounded=0;html=1;endArrow=block;",
    "endFill=1;exitX=1;exitY=0.5;entryX=0;entryY=0.5;"
  )
  rightFromLine <- paste0(
    "edgeStyle=orthogonalEdgeStyle;rounded=0;html=1;endArrow=block;",
    "endFill=1;exitX=0.5;exitY=1;entryX=0;entryY=0.5;"
  )

  cells <- c('      <mxCell id="0"/>', '      <mxCell id="1" parent="0"/>')
  for (n in g$nodes) {
    shape <- if (n$kind == "diamond") "rhombus;" else "rounded=1;"
    bold <- if (n$class == "final" || n$id == "start") "fontStyle=1;" else ""
    style <- sprintf(
      "%swhiteSpace=wrap;html=1;fillColor=%s;strokeColor=%s;fontSize=13;%s",
      shape, fill[[n$class]], stroke[[n$class]], bold
    )
    w <- if (n$kind == "diamond") diamondWidth else
      if (n$lane == "side") sideWidth else boxWidth
    h <- if (n$kind == "diamond") diamondHeight else
      if (n$lane == "side") sideHeight else boxHeight
    cells <- c(cells, .mxCell(
      n$id, n$text, style, vertex = TRUE,
      x = if (n$lane == "side") xSide else xMain,
      y = yStart + n$row * verticalGap, width = w, height = h
    ))
  }
  for (i in seq_along(g$edges)) {
    edge <- g$edges[[i]]
    style <- if (edge$dir != "right") down else
      if (opts$style == "diamond") right else rightFromLine
    cells <- c(cells, .mxCell(paste0("edge_", i), edge$label, style,
                              edge = TRUE, source = edge$from,
                              target = edge$to))
  }

  graph <- paste(c(
    paste0('<mxGraphModel dx="1200" dy="800" grid="1" gridSize="10" ',
           'guides="1" tooltips="1" connect="1" arrows="1" fold="1" ',
           'page="1" pageScale="1" pageWidth="1169" pageHeight="1654" ',
           'math="0" shadow="0">'),
    "  <root>", cells, "  </root>", "</mxGraphModel>"
  ), collapse = "\n")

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
