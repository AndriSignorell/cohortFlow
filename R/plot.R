#' Plot a cohort flow
#'
#' Draws the flow chart with base graphics, using the same diagram model as the
#' Mermaid, draw.io and Graphviz exporters. This keeps the package usable
#' without any external renderer. Long labels are wrapped to the width of their
#' box, and the text size is chosen so that the chart fills the device.
#'
#' @inheritParams asMermaid
#' @param y unused, for consistency with the generic
#' @param cex character expansion for node labels, relative to the size that fits
#'   the device
#' @param boxWidth,sideWidth width of main-path and side-path boxes, as a
#'   fraction of the plot width
#' @param col named vector of fill colours, overriding single classes of
#'   `keep`, `final`, `remove`, `side`, `outcome` and `decision`
#' @param border colour of box borders; `NA` suppresses them
#' @param arrowCol colour of the connecting arrows, independent of `border`
#' @param mar figure margins
#' @param ... further arguments passed to [text()]
#'
#' @return the diagram model, invisibly
#' @export
#'
#' @examples
#' fc <- cohortFlow(data.frame(age = c(12, 22, 35, 41))) |>
#'   exclude(age < 18, label = "Younger than 18 years")
#' plot(fc, style = "consort")
plot.CohortFlow <- function(x, y = NULL, finalLabel = NULL, finalNote = NULL,
                            showPercent = FALSE, percentDigits = 1L,
                            percentBasis = c("step", "initial"),
                            decimalMark = ".", bigMark = "'", labels = NULL,
                            style = c("diamond", "consort"),
                            finalNode = c("auto", "always", "never"),
                            showReasons = TRUE, cex = 0.8,
                            boxWidth = 0.34, sideWidth = 0.34, col = NULL,
                            border = "#555555", arrowCol = "#555555",
                            mar = c(0.5, 0.5, 0.5, 0.5), ...) {
  .checkFlow(x)
  .checkNumber(cex, "cex", positive = TRUE)
  .checkNumber(boxWidth, "boxWidth", positive = TRUE)
  .checkNumber(sideWidth, "sideWidth", positive = TRUE)
  opts <- .diagramOptions(finalLabel, finalNote, showPercent, percentDigits,
                          match.arg(percentBasis), decimalMark, bigMark,
                          labels, match.arg(style), match.arg(finalNode),
                          showReasons)
  g <- .flowGraph(x, opts)

  fill <- c(keep = "#dff0d8", final = "#cde8c4", remove = "#f8d7da",
            side = "#eeeeee", outcome = "#dae8fc", decision = "#ffffff")
  if (!is.null(col)) {
    if (is.null(names(col)) || !all(names(col) %in% names(fill))) {
      stop(sprintf("`col` must be named; known classes are %s.",
                   paste(names(fill), collapse = ", ")), call. = FALSE)
    }
    fill[names(col)] <- col
  }

  xMain <- 0.28
  xSide <- 0.74

  op <- par(mar = mar)
  on.exit(par(op), add = TRUE)
  plot.new()

  layout <- .plotLayout(g, cex, boxWidth, sideWidth)
  rowUnit <- layout$rowUnit
  cexUse <- layout$cex
  plot.window(xlim = c(0, 1),
              ylim = c(g$rows * rowUnit + layout$pad, -layout$pad),
              xaxs = "i", yaxs = "i")

  geom <- lapply(seq_along(g$nodes), function(i) {
    n <- g$nodes[[i]]
    list(id = n$id, x = if (n$lane == "side") xSide else xMain,
         y = n$row * rowUnit, w = layout$width[i], h = layout$height[i],
         lines = layout$lines[[i]], node = n)
  })
  names(geom) <- vapply(geom, function(z) z$id, character(1))

  for (edge in g$edges) {
    from <- geom[[edge$from]]
    to <- geom[[edge$to]]
    if (edge$dir == "right") {
      yAt <- if (is.na(edge$atRow)) to$y else edge$atRow * rowUnit
      x0 <- if (opts$style == "diamond") from$x + from$w / 2 else from$x
      .flowArrow(x0, yAt, to$x - to$w / 2, yAt, arrowCol)
      if (nzchar(edge$label)) {
        text((x0 + to$x - to$w / 2) / 2, yAt,
                       labels = edge$label, pos = 3, cex = cexUse * 0.85,
                       offset = 0.2)
      }
    } else {
      .flowArrow(from$x, from$y + from$h / 2, from$x, to$y - to$h / 2,
                 arrowCol)
      if (nzchar(edge$label)) {
        text(from$x, (from$y + from$h / 2 + to$y - to$h / 2) / 2,
                       labels = edge$label, pos = 4, cex = cexUse * 0.85,
                       offset = 0.2)
      }
    }
  }

  for (z in geom) {
    bg <- fill[[z$node$class]]
    if (z$node$kind == "diamond") {
      polygon(
        c(z$x - z$w / 2, z$x, z$x + z$w / 2, z$x),
        c(z$y, z$y - z$h / 2, z$y, z$y + z$h / 2),
        col = bg, border = border
      )
    } else {
      rect(z$x - z$w / 2, z$y - z$h / 2, z$x + z$w / 2,
                     z$y + z$h / 2, col = bg, border = border)
    }
    yy <- z$y + (seq_along(z$lines) - (length(z$lines) + 1) / 2) *
      layout$lineHeight
    text(z$x, yy, labels = z$lines, cex = cexUse, ...)
  }

  invisible(g)
}

# Text size, line breaks and box heights, in inches until the final conversion
# to layout units (one unit is one text line at the full size).
#
# Labels are wrapped to the width of their box. Wrapping makes boxes taller and
# hence the text smaller, so the size is lowered until text of that size, wrapped
# at that size, fits its boxes and the boxes fit the figure region.
.plotLayout <- function(g, cex, boxWidth, sideWidth) {
  pin <- par("pin")
  isSide <- vapply(g$nodes, function(n) n$lane == "side", logical(1))
  isDiamond <- vapply(g$nodes, function(n) n$kind == "diamond", logical(1))
  width <- ifelse(isSide, sideWidth, boxWidth)
  # A rhombus only offers about half its bounding box to the label.
  avail <- 0.92 * pin[1L] * width * ifelse(isDiamond, 0.55, 1)
  em <- strheight("Mg", units = "inches", cex = 1)
  leading <- 1.55
  # Height of a text line; above the default `cex` the boxes grow with the text.
  lineUnit <- max(1, 0.8 * leading * cex)

  text <- vapply(g$nodes, function(n) n$text, character(1))

  layout <- function(lines) {
    nl <- lengths(lines) * lineUnit
    height <- ifelse(isDiamond, pmax(nl + 0.9, nl / 0.45), nl + 0.9)
    rowUnit <- max(height) + 1.3
    pad <- max(height) / 2 + 0.95
    list(lines = lines, width = width, height = height, rowUnit = rowUnit,
         pad = pad, lineHeight = lineUnit,
         cex = 0.8 * cex * pin[2L] / (g$rows * rowUnit + 2 * pad) / em)
  }
  fits <- function(lines, size) {
    all(mapply(function(x, w) {
      max(strwidth(x, units = "inches", cex = size)) <= w
    }, lines, avail))
  }

  # Unwrapped labels give the shortest boxes and hence the largest text.
  # The cap keeps charts with very few boxes from being all lettering.
  size <- min(layout(strsplit(text, "\n", fixed = TRUE))$cex, 2 * cex)
  # 0.95^100 < 1%: the bound only guards against degenerate figure regions.
  for (i in seq_len(100L)) {
    lines <- Map(.wrapText, text, avail, size)
    out <- layout(lines)
    if (size <= out$cex && fits(lines, size)) break
    size <- size * 0.95
  }
  out$cex <- size
  out
}

# Greedy line filling by actual string width; existing line breaks are kept and
# a single word is never split, nor is a count such as "n = 53".
.wrapText <- function(text, width, cex) {
  fill <- function(line) {
    out <- character(0)
    current <- NULL
    for (word in strsplit(line, "(?<!=) (?!=)", perl = TRUE)[[1L]]) {
      candidate <- paste(c(current, word), collapse = " ")
      if (!is.null(current) &&
          strwidth(candidate, units = "inches", cex = cex) > width) {
        out <- c(out, current)
        candidate <- word
      }
      current <- candidate
    }
    if (is.null(current)) "" else c(out, current)
  }
  unlist(lapply(strsplit(text, "\n", fixed = TRUE)[[1L]], fill),
         use.names = FALSE)
}

# arrows() warns on zero-length segments, which occur whenever two boxes touch.
.flowArrow <- function(x0, y0, x1, y1, col) {
  if (isTRUE(all.equal(c(x0, y0), c(x1, y1)))) return(invisible(NULL))
  arrows(x0, y0, x1, y1, length = 0.08, col = col)
}
