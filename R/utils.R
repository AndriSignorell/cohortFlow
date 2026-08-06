.noteText <- function(note, arg = "note") {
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
  if (".data" %in% nms) {
    stop("`.data` is reserved and cannot be used as a column name.",
         call. = FALSE)
  }
  invisible(data)
}

.checkFlow <- function(x) {
  required <- c("data", "id", "initialN", "terminal", "steps")
  if (!inherits(x, "CohortFlow") || !is.list(x) ||
      !all(required %in% names(x)) || !is.data.frame(x$data) ||
      !is.numeric(x$initialN) || length(x$initialN) != 1L ||
      !is.finite(x$initialN) || x$initialN < 0 ||
      x$initialN != floor(x$initialN) ||
      !is.logical(x$terminal) || length(x$terminal) != 1L ||
      is.na(x$terminal) || !is.list(x$steps) || !length(x$steps) ||
      !all(vapply(x$steps, is.list, logical(1)))) {
    stop("`x` must be a valid CohortFlow object.", call. = FALSE)
  }
  if (!is.null(x$id) &&
      (!is.character(x$id) || length(x$id) != 1L || is.na(x$id) ||
       !x$id %in% names(x$data))) {
    stop("`x` must be a valid CohortFlow object.", call. = FALSE)
  }
  invisible(x)
}

.checkOpen <- function(x) {
  .checkFlow(x)
  if (isTRUE(x$terminal)) {
    stop(
      "The flow already has a terminal decision; no further steps can be added.",
      call. = FALSE
    )
  }
  invisible(x)
}

.captureExpr <- function(expr) {
  paste(deparse(expr, width.cutoff = 500L), collapse = " ")
}

.logicalIndex <- function(expr, data, env, na, what = "condition") {
  idx <- eval(expr, envir = data, enclos = env)
  if (!is.logical(idx) || !is.null(dim(idx)) || length(idx) != nrow(data)) {
    stop(sprintf("`%s` must return one-dimensional logical values, one per row.",
                 what), call. = FALSE)
  }
  if (anyNA(idx)) {
    if (na == "error") {
      stop(sprintf("`%s` produced missing values.", what), call. = FALSE)
    }
    idx[is.na(idx)] <- na %in% c("remove", "yes")
  }
  idx
}

.safePct <- function(n, denominator) {
  if (!length(denominator) || !is.finite(denominator) || denominator <= 0) {
    return(NA_real_)
  }
  100 * n / denominator
}

.formatN <- function(n, bigMark = "'") {
  format(n, big.mark = bigMark, scientific = FALSE, trim = TRUE)
}

.formatPct <- function(p, digits = 1L, decimalMark = ".") {
  paste0(formatC(p, format = "f", digits = digits,
                 decimal.mark = decimalMark), "%")
}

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

.mermaidEscape <- function(x) {
  x <- enc2utf8(as.character(x))
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\n", "<br/>", x, fixed = TRUE)
  x
}

.questionText <- function(label, note = NULL) {
  label <- sub("[?][[:space:]]*$", "", label)
  note <- .noteText(note)
  if (is.na(note)) paste0(label, "?") else paste0(label, "?\n", note)
}

.nodeText <- function(label, n = NULL, note = NULL, pct = NULL,
                      showPercent = FALSE, percentDigits = 1L,
                      decimalMark = ".", bigMark = "'") {
  out <- label
  if (!is.null(n)) out <- c(out, paste0("n = ", .formatN(n, bigMark)))
  if (showPercent && !is.null(pct) && is.finite(pct)) {
    out <- c(out, paste0("(", .formatPct(pct, percentDigits,
                                         decimalMark), ")"))
  }
  note <- .noteText(note)
  if (!is.na(note)) out <- c(out, note)
  paste(out, collapse = "\n")
}

.newStep <- function(step, type, label, note = NA_character_,
                     criterion = NA_character_, nIn = NA_integer_,
                     nEvent = NA_integer_, nRemoved = NA_integer_,
                     nRemaining = NA_integer_, pctEvent = NA_real_,
                     pctRemoved = NA_real_, yes = NA_character_,
                     no = NA_character_, nYes = NA_integer_,
                     nNo = NA_integer_, pctYes = NA_real_,
                     pctNo = NA_real_, terminal = FALSE,
                     idsEvent = NULL) {
  list(
    step = as.integer(step), type = type, label = label, note = note,
    criterion = criterion, nIn = nIn, nEvent = nEvent,
    nRemoved = nRemoved, nRemaining = nRemaining,
    pctEvent = pctEvent, pctRemoved = pctRemoved,
    yes = yes, no = no, nYes = nYes, nNo = nNo,
    pctYes = pctYes, pctNo = pctNo, terminal = terminal,
    idsEvent = idsEvent
  )
}

.eventIds <- function(x, idx) {
  if (is.null(x$id)) NULL else x$data[[x$id]][idx]
}

.validateDiagramArgs <- function(finalLabel, finalNote, showPercent,
                                 percentDigits, decimalMark, bigMark) {
  .checkCharacterScalar(finalLabel, "finalLabel")
  .noteText(finalNote, "finalNote")
  .checkFlag(showPercent, "showPercent")
  .checkWholeNumber(percentDigits, "percentDigits")
  .checkCharacterScalar(decimalMark, "decimalMark", allowEmpty = TRUE)
  .checkCharacterScalar(bigMark, "bigMark", allowEmpty = TRUE)
  if (nchar(decimalMark, type = "chars") != 1L) {
    stop("`decimalMark` must contain exactly one character.", call. = FALSE)
  }
  if (nchar(bigMark, type = "chars") > 1L) {
    stop("`bigMark` must contain at most one character.", call. = FALSE)
  }
  invisible(NULL)
}

.writeUtf8 <- function(text, file) {
  .checkCharacterScalar(file, "file")
  con <- base::file(file, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(text), con = con, useBytes = TRUE)
  invisible(normalizePath(file, mustWork = TRUE))
}
