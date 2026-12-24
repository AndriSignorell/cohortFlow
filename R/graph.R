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
  customFinal <- !is.null(finalLabel) || !is.null(finalNote)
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
       customFinal = customFinal,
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

.stripQuestion <- function(label) sub("[?][[:space:]]*$", "", label)

.questionText <- function(label, note = NULL) {
  label <- .stripQuestion(label)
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
                      n = NA_integer_, pct = NA_real_, stepLabel = NULL,
                      lines = NULL) {
    e$nodes[[id]] <- list(id = id, kind = kind, text = text, class = class,
                          lane = lane, row = e$row, replaceable = replaceable,
                          n = n, pct = pct, stepLabel = stepLabel,
                          lines = lines)
    id
  }
  addEdge <- function(from, to, label = "", dir = "down", atRow = NA_real_) {
    e$edges[[length(e$edges) + 1L]] <- list(from = from, to = to,
                                            label = label, dir = dir,
                                            atRow = atRow)
    invisible(NULL)
  }

  start <- x$steps[[1L]]
  startPct <- .safePct(start$nRemaining, x$initialN)
  addNode("start", "box", .nodeText(.stepLabel(start, L), start$nRemaining,
                                    start$note, startPct, opts),
          "keep", "main", n = start$nRemaining, pct = startPct)
  previous <- "start"
  finalAdded <- FALSE

  # The analysis sample is the cohort of the box before it and therefore shows
  # that box's percentage, not a trivial 100% of itself.
  finalText <- function(pct, stepLabel = NULL, lines = NULL) {
    .nodeText(paste(c(opts$finalLabel, stepLabel), collapse = ": "),
              nrow(x$data), opts$finalNote, pct, opts, lines = lines)
  }
  addFinal <- function(previous) {
    e$row <- e$row + 1
    pct <- e$nodes[[previous]]$pct
    addNode("final", "box", finalText(pct), "final", "main",
            n = nrow(x$data), pct = pct)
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
    label <- .stepLabel(s, L)
    consort <- opts$style == "consort"
    stepLabel <- NULL

    if (s$type %in% c("branch", "decide")) {
      # Without a diamond the boxes have to carry the question themselves.
      prefix <- if (consort) paste0(.stripQuestion(label), ": ") else ""
      mainPct <- .safePct(s$nNo, den)
      sideText <- .nodeText(paste0(prefix, s$yes), s$nYes,
                            if (consort) s$note else NULL,
                            .safePct(s$nYes, den), opts)
      mainText <- .nodeText(paste0(prefix, s$no), s$nNo, NULL, mainPct, opts)
      sideClass <- if (terminal) "outcome" else "side"
      mainClass <- if (terminal) "outcome" else "keep"
      replaceable <- FALSE
      eventLabelSide <- L$yes
      eventLabelMain <- L$no
      sideN <- s$nYes
      mainN <- s$nNo
    } else {
      eventName <- switch(s$type, link = L$notLinked, sample = L$notSampled,
                          reasons = label, L$excluded)
      mainPct <- .safePct(s$nRemaining, den)
      # Without a diamond the label goes where it is true: next to the event for
      # exclusions, into the main box for steps that select who stays.
      if (consort && !isTRUE(s$eventOnYes)) stepLabel <- label
      sideName <- if (consort && s$type == "exclude") {
        paste0(eventName, ": ", label)
      } else eventName
      mainName <- if (is.null(stepLabel)) L$remaining else stepLabel
      mainText <- .nodeText(mainName, s$nRemaining, NULL, mainPct, opts)
      sideClass <- "remove"
      mainClass <- "keep"
      replaceable <- TRUE
      eventLabelSide <- if (isTRUE(s$eventOnYes)) L$yes else L$no
      eventLabelMain <- if (isTRUE(s$eventOnYes)) L$no else L$yes
      # nEvent, not nRemoved: linkStep(keep = "all") records unmatched
      # observations without removing them.
      sideN <- s$nEvent
      mainN <- s$nRemaining
      sideText <- .nodeText(sideName, sideN, s$note,
                            .safePct(sideN, den), opts,
                            lines = .reasonLines(s, opts))
    }

    if (!s$type %in% c("branch", "decide") && !isTRUE(s$nRemoved > 0)) {
      # Nothing left the cohort, so there is no branch to draw: report the
      # step, and any counted-but-retained observations, on the main path.
      e$row <- e$row + 1
      isExclusion <- s$type %in% c("exclude", "reasons")
      if (isExclusion) {
        # The main count describes those retained, even when no one left.
        extra <- paste0(sideName, ": ", L$count, "0")
        if (s$type == "exclude" && !consort)
          extra <- paste0(eventName, ": ", label, ": ", L$count, "0")
        label <- L$remaining
      } else extra <- if (isTRUE(sideN > 0)) {
        paste0(eventName, ": ", L$count, .formatN(sideN, opts$bigMark))
      } else NULL
      # Kept with the node, so that relabelling it as the analysis sample does
      # not drop the documentation of the step.
      stepLines <- c(extra, .reasonLines(s, opts),
                     if (!is.na(s$note)) s$note)
      addNode(paste0("main_", sid), "box",
              .nodeText(label, s$nRemaining, NULL, mainPct, opts,
                        lines = stepLines),
              "keep", "main",
              replaceable = isExclusion && opts$customFinal, n = s$nRemaining,
              pct = mainPct, lines = stepLines)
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
        label, if (s$type %in% c("branch", "decide")) s$note else NULL
      )
      addNode(did, "diamond", question, "decision", "main")
      addEdge(previous, did)
      addNode(sideId, "box", sideText, sideClass, "side", n = sideN)
      addEdge(did, sideId, eventLabelSide, dir = "right", atRow = e$row)
      e$row <- e$row + 1
      addNode(mainId, "box", mainText, mainClass, "main", replaceable,
              n = mainN, pct = mainPct, stepLabel = stepLabel)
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
              n = mainN, pct = mainPct, stepLabel = stepLabel)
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
      e$nodes[[previous]]$text <- finalText(last$pct, last$stepLabel, last$lines)
      e$nodes[[previous]]$class <- "final"
    } else if (duplicate && !opts$customFinal) {
      # The last box already names the cohort (e.g. a branch outcome) and its
      # label is more informative than "Analysis sample": keep it as the end.
      e$nodes[[previous]]$class <- "final"
    } else {
      addFinal(previous)
    }
  }

  list(nodes = unname(e$nodes), edges = e$edges, rows = e$row)
}
