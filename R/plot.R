#' Plot a cohort flow
#'
#' Draws the flow chart with base graphics, using the same diagram model as the
#' Mermaid, draw.io and Graphviz exporters. This keeps the package usable
#' without any external renderer.
#'
#' @inheritParams asMermaid
#' @param y unused, for consistency with the generic
#' @param cex character expansion for node labels
#' @param boxWidth,sideWidth width of main-path and side-path boxes, as a
#'   fraction of the plot width
#' @param col named vector of fill colours, overriding single classes of
#'   `keep`, `final`, `remove`, `side`, `outcome` and `decision`
#' @param border colour of box borders; `NA` suppresses them
#' @param arrowCol colour of the connecting arrows, independent of `border`
#' @param mar figure margins
#' @param ... further arguments passed to [graphics::text()]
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

  op <- graphics::par(mar = mar)
  on.exit(graphics::par(op), add = TRUE)
  graphics::plot.new()

  # The layout is computed in "text line" units: one row holds the tallest box
  # plus a gap, and cex is derived from the device so that the labels actually
  # fit both vertically and horizontally.
  lines <- lapply(g$nodes, function(n) strsplit(n$text, "\n", fixed = TRUE)[[1L]])
  maxLines <- max(vapply(lines, length, integer(1)))
  rowUnit <- maxLines + 2.2
  pad <- maxLines / 2 + 1.4
  graphics::plot.window(xlim = c(0, 1),
                        ylim = c(g$rows * rowUnit + pad, -pad),
                        xaxs = "i", yaxs = "i")

  cexFit <- 0.8 / abs(graphics::strheight("Mg", cex = 1))
  widths <- vapply(seq_along(g$nodes), function(i) {
    w <- if (g$nodes[[i]]$lane == "side") sideWidth else boxWidth
    # A rhombus only offers about half its bounding box to the label.
    if (g$nodes[[i]]$kind == "diamond") w <- w * 0.55
    0.92 * w / max(graphics::strwidth(lines[[i]], cex = cexFit))
  }, numeric(1))
  cexUse <- cex * cexFit * min(1, min(widths))
  lineHeight <- abs(graphics::strheight("Mg", cex = cexUse)) * 1.3

  geom <- lapply(seq_along(g$nodes), function(i) {
    n <- g$nodes[[i]]
    nl <- length(lines[[i]])
    list(id = n$id, x = if (n$lane == "side") xSide else xMain,
         y = n$row * rowUnit,
         w = if (n$lane == "side") sideWidth else boxWidth,
         h = nl * lineHeight + 0.9, lines = lines[[i]], node = n)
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
        graphics::text((x0 + to$x - to$w / 2) / 2, yAt,
                       labels = edge$label, pos = 3, cex = cexUse * 0.85,
                       offset = 0.2)
      }
    } else {
      .flowArrow(from$x, from$y + from$h / 2, from$x, to$y - to$h / 2,
                 arrowCol)
      if (nzchar(edge$label)) {
        graphics::text(from$x, (from$y + from$h / 2 + to$y - to$h / 2) / 2,
                       labels = edge$label, pos = 4, cex = cexUse * 0.85,
                       offset = 0.2)
      }
    }
  }

  for (z in geom) {
    bg <- fill[[z$node$class]]
    if (z$node$kind == "diamond") {
      graphics::polygon(
        c(z$x - z$w / 2, z$x, z$x + z$w / 2, z$x),
        c(z$y, z$y - z$h / 2, z$y, z$y + z$h / 2),
        col = bg, border = border
      )
    } else {
      graphics::rect(z$x - z$w / 2, z$y - z$h / 2, z$x + z$w / 2,
                     z$y + z$h / 2, col = bg, border = border)
    }
    yy <- z$y + (seq_along(z$lines) - (length(z$lines) + 1) / 2) * lineHeight
    graphics::text(z$x, yy, labels = z$lines, cex = cexUse, ...)
  }

  invisible(g)
}

# arrows() warns on zero-length segments, which occur whenever two boxes touch.
.flowArrow <- function(x0, y0, x1, y1, col) {
  if (isTRUE(all.equal(c(x0, y0), c(x1, y1)))) return(invisible(NULL))
  graphics::arrows(x0, y0, x1, y1, length = 0.08, col = col)
}
