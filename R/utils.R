# ---------------------------------------------------------------------------
# Validation helpers
#
# NOTE: .checkCharacterScalar(), .checkFlag(), .checkWholeNumber() and
# .checkNumber() duplicate functionality that belongs in bedrock. They are kept
# local until the corresponding bedrock helpers are stable; the call sites do
# not change when they move.
# ---------------------------------------------------------------------------

.checkCharacterScalar <- function(x, arg, allowEmpty = FALSE) {
  if (!is.character(x) || length(x) != 1L || is.na(x) ||
      (!allowEmpty && !nzchar(x))) {
    stop(sprintf("`%s` must be a non-missing character scalar%s.",
                 arg, if (allowEmpty) "" else " with at least one character"),
         call. = FALSE)
  }
  invisible(x)
}

.checkFlag <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop(sprintf("`%s` must be TRUE or FALSE.", arg), call. = FALSE)
  }
  invisible(x)
}

.checkWholeNumber <- function(x, arg, minimum = 0L) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x < minimum || x != floor(x)) {
    stop(sprintf("`%s` must be a whole number not smaller than %s.",
                 arg, minimum), call. = FALSE)
  }
  invisible(x)
}

.checkNumber <- function(x, arg, positive = FALSE) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      (positive && x <= 0)) {
    stop(sprintf("`%s` must be a %sfinite numeric scalar.",
                 arg, if (positive) "positive " else ""), call. = FALSE)
  }
  invisible(x)
}

.checkDataNames <- function(data) {
  nms <- names(data)
  if (is.null(nms) || any(!nzchar(nms)) || anyDuplicated(nms)) {
    stop("`data` must have unique, non-empty column names.", call. = FALSE)
  }
  .checkReserved(nms)
  invisible(data)
}

# `.data` is the pronoun of the evaluation mask, `.step` and `.reason` are the
# columns flowExcluded() prepends. Checked wherever a column can enter the study
# sample, so that a clash surfaces at once and not when the result is read.
.checkReserved <- function(nms) {
  clash <- intersect(nms, c(".data", ".step", ".reason"))
  if (length(clash)) {
    stop(sprintf("%s is reserved and cannot be used as a column name.",
                 paste0("`", clash, "`", collapse = ", ")), call. = FALSE)
  }
  invisible(nms)
}

.checkFlow <- function(x, arg = "x") {
  required <- c("data", "id", "initialN", "terminal", "history", "steps")
  if (!inherits(x, "CohortFlow") || !is.list(x) ||
      !all(required %in% names(x)) || !is.data.frame(x$data) ||
      !is.numeric(x$initialN) || length(x$initialN) != 1L ||
      !is.finite(x$initialN) || x$initialN < 0 ||
      x$initialN != floor(x$initialN) ||
      !is.logical(x$terminal) || length(x$terminal) != 1L ||
      is.na(x$terminal) || !is.logical(x$history) ||
      length(x$history) != 1L || is.na(x$history) ||
      !is.list(x$steps) || !length(x$steps) ||
      !all(vapply(x$steps, is.list, logical(1)))) {
    stop(sprintf("`%s` must be a valid CohortFlow object.", arg), call. = FALSE)
  }
  if (!is.null(x$id) &&
      (!is.character(x$id) || length(x$id) != 1L || is.na(x$id) ||
       !x$id %in% names(x$data))) {
    stop(sprintf("`%s` must be a valid CohortFlow object.", arg), call. = FALSE)
  }
  invisible(x)
}

.checkOpen <- function(x, arg = "x") {
  .checkFlow(x, arg)
  if (isTRUE(x$terminal)) {
    stop(
      "The flow already has a terminal decision; no further steps can be added.",
      call. = FALSE
    )
  }
  invisible(x)
}

.checkNote <- function(note, arg = "note") {
  if (is.null(note) || !length(note)) return(NA_character_)
  if (is.character(note) && length(note) == 1L && is.na(note)) {
    return(NA_character_)
  }
  if (!is.character(note) || anyNA(note)) {
    stop(sprintf("`%s` must be a character vector without missing values.", arg),
         call. = FALSE)
  }
  paste(note, collapse = "\n")
}

# Kept for backward compatibility inside the package.
.noteText <- .checkNote

# ---------------------------------------------------------------------------
# Non-standard evaluation
# ---------------------------------------------------------------------------

.captureExpr <- function(expr) {
  paste(deparse(expr, width.cutoff = 500L), collapse = " ")
}

# Evaluation mask shared by derive() and all condition-based steps, so that the
# `.data` pronoun means the same thing everywhere.
.dataMask <- function(data, env) {
  mask <- list2env(as.list(data), parent = env)
  mask$.data <- data
  mask
}

# Returns the resolved condition and which of its values were missing before
# `na` was applied, so that the audit trail can report them.
.logicalIndex <- function(expr, data, env, na, what = "condition") {
  idx <- eval(expr, envir = .dataMask(data, env))
  if (!is.logical(idx) || !is.null(dim(idx)) || length(idx) != nrow(data)) {
    stop(sprintf("`%s` must return one-dimensional logical values, one per row.",
                 what), call. = FALSE)
  }
  missing <- is.na(idx)
  if (any(missing)) {
    if (na == "error") {
      stop(sprintf("`%s` produced missing values.", what), call. = FALSE)
    }
    idx[missing] <- na %in% c("remove", "yes")
  }
  list(idx = idx, missing = missing)
}

# ---------------------------------------------------------------------------
# Numbers and text
# ---------------------------------------------------------------------------

.safePct <- function(n, denominator) {
  if (!length(denominator) || !is.finite(denominator) || denominator <= 0) {
    return(NA_real_)
  }
  100 * n / denominator
}

# Single point of contact for count formatting; swap the body for pharos::fm()
# once that dependency is in place.
.formatN <- function(n, bigMark = "'") {
  format(n, big.mark = bigMark, scientific = FALSE, trim = TRUE)
}

.formatPct <- function(p, digits = 1L, decimalMark = ".") {
  out <- paste0(formatC(p, format = "f", digits = digits,
                        decimal.mark = decimalMark), "%")
  out[is.na(p)] <- NA_character_
  out
}

# Numbers used as geometry attributes: never scientific notation, because
# as.character(1e5) is "1e+05" and mxGeometry rejects it.
.formatCoord <- function(x) {
  format(x, scientific = FALSE, trim = TRUE, digits = 15L)
}

# ---------------------------------------------------------------------------
# Escaping
# ---------------------------------------------------------------------------

.xmlEscape <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&apos;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\n", "&#xa;", x, fixed = TRUE)
  x
}

.htmlEscape <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  gsub("\n", "<br>", x, fixed = TRUE)
}

# draw.io labels are rendered as HTML (html=1), so they must be escaped twice:
# once for HTML, once for the XML attribute that carries them.
.mxText <- function(x) .xmlEscape(.htmlEscape(x))

.mermaidEscape <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\n", "<br/>", x, fixed = TRUE)
}

# `eol` is the DOT line break: "\\n" centres a line, "\\l" left-justifies it.
.dotEscape <- function(x, eol = "\\n") {
  x <- enc2utf8(as.character(x))
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub('"', '\\"', x, fixed = TRUE)
  gsub("\n", eol, x, fixed = TRUE)
}

# ---------------------------------------------------------------------------
# Step records
# ---------------------------------------------------------------------------

.newStep <- function(step, type, label, note = NA_character_,
                     criterion = NA_character_, nIn = NA_integer_,
                     nEvent = NA_integer_, nMissing = NA_integer_,
                     nRemoved = NA_integer_,
                     nRemaining = NA_integer_, pctEvent = NA_real_,
                     pctRemoved = NA_real_, yes = NA_character_,
                     no = NA_character_, nYes = NA_integer_,
                     nNo = NA_integer_, pctYes = NA_real_,
                     pctNo = NA_real_, terminal = FALSE,
                     eventOnYes = TRUE, idsEvent = NULL, reasons = NULL,
                     removed = NULL, idxEvent = NULL, addedCols = NULL,
                     changedCols = NULL, labelKey = NA_character_) {
  list(
    step = as.integer(step), type = type, label = label, note = note,
    criterion = criterion, nIn = nIn, nEvent = nEvent,
    nMissing = nMissing, nRemoved = nRemoved, nRemaining = nRemaining,
    pctEvent = pctEvent, pctRemoved = pctRemoved,
    yes = yes, no = no, nYes = nYes, nNo = nNo,
    pctYes = pctYes, pctNo = pctNo, terminal = terminal,
    eventOnYes = eventOnYes, idsEvent = idsEvent, reasons = reasons,
    removed = removed, idxEvent = idxEvent, addedCols = addedCols,
    changedCols = changedCols, labelKey = labelKey
  )
}

# Text of a step label. Labels the user did not supply are looked up in the
# label set, so that they follow the language of the output.
.stepLabel <- function(s, labels) {
  if (is.na(s$labelKey)) s$label else labels[[s$labelKey]]
}

.eventIds <- function(x, idx) {
  if (is.null(x$id)) NULL else x$data[[x$id]][idx]
}

# Appends a step and, when history is enabled, the delta needed by undo() and
# flowExcluded(): the removed rows plus the column changes, never a full copy
# of the study sample.
#
# `mid` is the data after this step's column changes but before its row
# removal, so that the stored rows share the schema of the new state.
.addStep <- function(x, step, newData = NULL, idx = NULL, mid = NULL,
                     addedCols = NULL, changedCols = NULL) {
  if (isTRUE(x$history)) {
    removed <- !is.null(idx) && isTRUE(step$nRemoved > 0)
    if (removed) {
      step$removed <- (if (is.null(mid)) x$data else mid)[idx, , drop = FALSE]
      step$idxEvent <- idx
    }
    step$addedCols <- addedCols
    step$changedCols <- changedCols
  }
  if (!is.null(newData)) x$data <- newData
  x$steps[[length(x$steps) + 1L]] <- step
  x
}

# Reverses one step: rows first (both frames share the post-step schema), then
# the column changes.
.undoStep <- function(data, s) {
  if (!is.null(s$removed) && nrow(s$removed)) {
    idx <- s$idxEvent
    ord <- order(c(which(!idx), which(idx)))
    data <- rbind(data, s$removed)[ord, , drop = FALSE]
  }
  if (length(s$addedCols)) data[s$addedCols] <- NULL
  for (nm in names(s$changedCols)) data[[nm]] <- s$changedCols[[nm]]
  data
}

# Integer codes over the union of both key sides. Row keys are pasted from
# codes, never from the values themselves, so no separator can occur inside a
# component; rows with a missing key component never match.
.keyIndex <- function(left, right) {
  nl <- if (length(left)) length(left[[1L]]) else 0L
  codes <- lapply(seq_along(left), function(i) {
    l <- .keyValues(left[[i]])
    r <- .keyValues(right[[i]])
    if (!identical(class(l), class(r)) && !(is.numeric(l) && is.numeric(r))) {
      stop(sprintf("Key columns `%s` and `%s` have incompatible types (%s, %s).",
                   names(left)[i], names(right)[i], class(l)[1L], class(r)[1L]),
           call. = FALSE)
    }
    both <- c(l, r)
    out <- match(both, unique(both))
    out[is.na(both)] <- NA_integer_
    out
  })
  key <- do.call(paste, c(codes, list(sep = "\r")))
  key[Reduce(`|`, lapply(codes, is.na))] <- NA_character_
  list(left = key[seq_len(nl)], right = key[nl + seq_along(right[[1L]])])
}

# Factor codes are an implementation detail: keys are compared by label.
.keyValues <- function(x) if (is.factor(x)) as.character(x) else x

.writeUtf8 <- function(text, file) {
  .checkCharacterScalar(file, "file")
  con <- base::file(file, open = "wb")  # base:: needed: `file` is also the argument name
  on.exit(close(con), add = TRUE)
  writeLines(sub("\n$", "", enc2utf8(text)), con = con, useBytes = TRUE)
  close(con)
  on.exit()
  invisible(normalizePath(file, mustWork = TRUE))
}
