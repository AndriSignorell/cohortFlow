.note_text <- function(note) {
  if (is.null(note) || !length(note)) return(NA_character_)
  paste(as.character(note), collapse = "\n")
}

.check_flow <- function(x) {
  if (!inherits(x, "CohortFlow")) {
    stop("`x` must be a CohortFlow object.", call. = FALSE)
  }
  invisible(x)
}

.check_open <- function(x) {
  .check_flow(x)
  if (isTRUE(x$terminal)) {
    stop(
      "The flow already has a terminal decision; no further steps can be added.",
      call. = FALSE
    )
  }
  invisible(x)
}

.capture_expr <- function(expr) {
  paste(deparse(expr, width.cutoff = 500L), collapse = " ")
}

.logical_index <- function(expr, data, env, na, what = "condition") {
  idx <- eval(expr, envir = data, enclos = env)
  if (!is.logical(idx) || length(idx) != nrow(data)) {
    stop(sprintf("`%s` must return one logical value per row.", what),
         call. = FALSE)
  }
  if (anyNA(idx)) {
    if (na == "error") {
      stop(sprintf("`%s` produced NA values.", what), call. = FALSE)
    }
    idx[is.na(idx)] <- na %in% c("remove", "yes")
  }
  idx
}

.format_n <- function(n, big.mark = "'") {
  format(n, big.mark = big.mark, scientific = FALSE, trim = TRUE)
}

.format_pct <- function(p, digits = 1L, decimal.mark = ".") {
  paste0(formatC(p, format = "f", digits = digits,
                 decimal.mark = decimal.mark), "%")
}

.xml_escape <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x <- gsub("'", "&apos;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\n", "&#xa;", x, fixed = TRUE)
  x
}

.mermaid_escape <- function(x) {
  x <- as.character(x)
  for (ch in c('"', "[", "]", "{", "}")) {
    x <- gsub(ch, if (ch == '"') "'" else "", x, fixed = TRUE)
  }
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x
}

.node_text <- function(label, n = NULL, note = NULL, pct = NULL,
                       show_percent = FALSE, percent_digits = 1L,
                       decimal.mark = ".", big.mark = "'") {
  out <- label
  if (!is.null(n)) out <- c(out, paste0("n = ", .format_n(n, big.mark)))
  if (show_percent && !is.null(pct) && is.finite(pct)) {
    out <- c(out, paste0("(", .format_pct(pct, percent_digits,
                                          decimal.mark), ")"))
  }
  note <- .note_text(note)
  if (!is.na(note)) out <- c(out, note)
  paste(out, collapse = "\n")
}
