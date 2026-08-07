# ---------------------------------------------------------------------------
# One diagram model for all backends.
#
# .flowGraph() converts a CohortFlow into a node/edge list with a lane ("main"
# or "side") and a row index. Mermaid, draw.io, Graphviz and the base plot
# method differ only in how they render that model, which keeps the layout
# rules and the wording in a single place.
# ---------------------------------------------------------------------------

.diagramOptions <- function(finalLabel = NULL, finalNote = NULL,
                            showPercent = FALSE, percentDigits = 1L,
                            percentBasis = "step", decimalMark = ".",
                            bigMark = "'", labels = NULL, style = "diamond",
                            finalNode = "auto", showReasons = TRUE) {
  labels <- .checkLabels(labels)
  if (is.null(finalLabel)) finalLabel <- labels$final
  .checkCharacterScalar(finalLabel, "finalLabel")
  finalNote <- .checkNote(finalNote, "finalNote")
  .checkFlag(showPercent, "showPercent")
  .checkFlag(showReasons, "showReasons")
  .checkWholeNumber(percentDigits, "percentDigits")
  .checkCharacterScalar(decimalMark, "decimalMark")
  .checkCharacterScalar(bigMark, "bigMark", allowEmpty = TRUE)
  if (nchar(decimalMark, type = "chars") != 1L) {
    stop("`decimalMark` must contain exactly one character.", call. = FALSE)
  }
  if (nchar(bigMark, type = "chars") > 1L) {
    stop("`bigMark` must contain at most one character.", call. = FALSE)
  }
  list(finalLabel = finalLabel, finalNote = finalNote,
       showPercent = showPercent, percentDigits = percentDigits,
       percentBasis = percentBasis, decimalMark = decimalMark,
       bigMark = bigMark, labels = labels, style = style,
       finalNode = finalNode, showReasons = showReasons)
}

.nodeText <- function(label, n = NULL, note = NULL, pct = NULL, opts,
                      lines = NULL) {
  out <- label
  if (!is.null(n)) {
    out <- c(out, paste0(opts$labels$count, .formatN(n, opts$bigMark)))
  }
  if (isTRUE(opts$showPercent) && !is.null(pct) && is.finite(pct)) {
    out <- c(out, paste0("(", .formatPct(pct, opts$percentDigits,
                                         opts$decimalMark), ")"))
  }
  if (length(lines)) out <- c(out, lines)
  note <- .checkNote(note)
  if (!is.na(note)) out <- c(out, note)
  paste(out, collapse = "\n")
}

.questionText <- function(label, note = NULL) {
  label <- sub("[?][[:space:]]*$", "", label)
  note <- .checkNote(note)
  if (is.na(note)) paste0(label, "?") else paste0(label, "?\n", note)
}

.reasonLines <- function(s, opts) {
  if (!isTRUE(opts$showReasons) || is.null(s$reasons)) return(NULL)
  sprintf("- %s (%s%s)", s$reasons$reason, opts$labels$count,
          .formatN(s$reasons$n, opts$bigMark))
}

.flowGraph <- function(x, opts) {
  L <- opts$labels
  e <- new.env(parent = emptyenv())
  e$nodes <- list()
  e$edges <- list()
  e$row <- 0

  addNode <- function(id, kind, text, class, lane, replaceable = FALSE,
                      n = NA_integer_) {
    e$nodes[[id]] <- list(id = id, kind = kind, text = text, class = class,
                          lane = lane, row = e$row, replaceable = replaceable,
                          n = n)
    id
  }
  addEdge <- function(from, to, label = "", dir = "down", atRow = NA_real_) {
    e$edges[[length(e$edges) + 1L]] <- list(from = from, to = to,
                                            label = label, dir = dir,
                                            atRow = atRow)
    invisible(NULL)
  }

  start <- x$steps[[1L]]
  addNode("start", "box", .nodeText(start$label, start$nRemaining, start$note,
                                    .safePct(start$nRemaining, x$initialN),
                                    opts),
          "keep", "main", n = start$nRemaining)
  previous <- "start"
  finalAdded <- FALSE

  finalText <- function() {
    n <- nrow(x$data)
    den <- if (opts$percentBasis == "step") n else x$initialN
    .nodeText(opts$finalLabel, n, opts$finalNote, .safePct(n, den), opts)
  }
  addFinal <- function(previous) {
    e$row <- e$row + 1
    addNode("final", "box", finalText(), "final", "main",
            n = nrow(x$data))
    addEdge(previous, "final")
    "final"
  }

  for (s in x$steps[-1L]) {
    if (s$type == "derive") next

    if (s$type == "decide" && !finalAdded) {
      if (opts$finalNode != "never") previous <- addFinal(previous)
      finalAdded <- TRUE
    }

    sid <- s$step
    den <- if (opts$percentBasis == "step") s$nIn else x$initialN
    terminal <- isTRUE(s$terminal)

    if (s$type %in% c("branch", "decide")) {
      sideText <- .nodeText(s$yes, s$nYes, NULL, .safePct(s$nYes, den), opts)
      mainText <- .nodeText(s$no, s$nNo, NULL, .safePct(s$nNo, den), opts)
      sideClass <- if (terminal) "outcome" else "side"
      mainClass <- if (terminal) "outcome" else "keep"
      replaceable <- FALSE
      eventLabelSide <- L$yes
      eventLabelMain <- L$no
      sideN <- s$nYes
      mainN <- s$nNo
    } else {
      eventName <- switch(s$type, link = L$notLinked, sample = L$notSampled,
                          reasons = s$label, L$excluded)
      sideText <- .nodeText(eventName, s$nRemoved, s$note,
                            .safePct(s$nRemoved, den), opts,
                            lines = .reasonLines(s, opts))
      mainText <- .nodeText(L$remaining, s$nRemaining, NULL,
                            .safePct(s$nRemaining, den), opts)
      sideClass <- "remove"
      mainClass <- "keep"
      replaceable <- TRUE
      eventLabelSide <- if (isTRUE(s$eventOnYes)) L$yes else L$no
      eventLabelMain <- if (isTRUE(s$eventOnYes)) L$no else L$yes
      # nEvent, not nRemoved: linkStep(keep = "all") records unmatched
      # observations without removing them.
      sideN <- s$nEvent
      mainN <- s$nRemaining
      sideText <- .nodeText(eventName, sideN, s$note,
                            .safePct(sideN, den), opts,
                            lines = .reasonLines(s, opts))
    }

    if (!s$type %in% c("branch", "decide") && !isTRUE(s$nRemoved > 0)) {
      # Nothing left the cohort, so there is no branch to draw: report the
      # step, and any counted-but-retained observations, on the main path.
      e$row <- e$row + 1
      extra <- if (isTRUE(sideN > 0)) {
        paste0(eventName, ": ", L$count, .formatN(sideN, opts$bigMark))
      } else NULL
      addNode(paste0("main_", sid), "box",
              .nodeText(s$label, s$nRemaining, s$note,
                        .safePct(s$nRemaining, den), opts,
                        lines = c(extra, .reasonLines(s, opts))),
              "keep", "main", n = s$nRemaining)
      addEdge(previous, paste0("main_", sid))
      previous <- paste0("main_", sid)
      next
    }

    sideId <- paste0("side_", sid)
    mainId <- paste0("main_", sid)

    if (opts$style == "diamond") {
      e$row <- e$row + 1
      did <- paste0("decision_", sid)
      question <- .questionText(
        s$label, if (s$type %in% c("branch", "decide")) s$note else NULL
      )
      addNode(did, "diamond", question, "decision", "main")
      addEdge(previous, did)
      addNode(sideId, "box", sideText, sideClass, "side", n = sideN)
      addEdge(did, sideId, eventLabelSide, dir = "right", atRow = e$row)
      e$row <- e$row + 1
      addNode(mainId, "box", mainText, mainClass, "main", replaceable,
              n = mainN)
      addEdge(did, mainId, eventLabelMain)
    } else {
      # CONSORT style: no decision diamonds, the side box tees off the arrow.
      e$row <- e$row + 1
      sideRow <- e$row - 0.5
      old <- e$row
      e$row <- sideRow
      addNode(sideId, "box", sideText, sideClass, "side", n = sideN)
      e$row <- old
      addNode(mainId, "box", mainText, mainClass, "main", replaceable,
              n = mainN)
      addEdge(previous, mainId)
      addEdge(previous, sideId, "", dir = "right", atRow = sideRow)
    }

    if (!terminal) previous <- mainId
  }

  if (!finalAdded && opts$finalNode != "never") {
    last <- e$nodes[[previous]]
    duplicate <- opts$finalNode == "auto" && !is.null(last) &&
      isTRUE(last$n == nrow(x$data))
    if (duplicate && isTRUE(last$replaceable)) {
      # A trailing "Remaining" box and the analysis-sample box would carry the
      # same count: relabel instead of drawing both.
      e$nodes[[previous]]$text <- finalText()
      e$nodes[[previous]]$class <- "final"
    } else if (duplicate) {
      # The last box already names the cohort (e.g. a branch outcome) and its
      # label is more informative than "Analysis sample": keep it as the end.
      e$nodes[[previous]]$class <- "final"
    } else {
      addFinal(previous)
    }
  }

  list(nodes = unname(e$nodes), edges = e$edges, rows = e$row)
}
