#' Labels used in diagrams and tables
#'
#' Collects the texts that the diagrams and [attritionTable()] add on their own,
#' including the default labels of the steps, so that both can be produced in a
#' language other than English. Labels supplied by the user are never changed,
#' and column names and the console output of `print()` remain English. Individual entries can be overridden; unnamed defaults are taken
#' from `language`. The default label set for a session can be stored in the
#' option `cohortFlow.labels`.
#'
#' @param language built-in label set to start from
#' @param ... named overrides for single labels, e.g. `excluded = "Ausschluss"`
#'
#' @return object of class `CohortFlowLabels`
#' @export
#'
#' @examples
#' flowLabels("de")
#' flowLabels(final = "Auswertungsstichprobe")
flowLabels <- function(language = c("en", "de", "fr"), ...) {
  language <- match.arg(language)
  sets <- list(
    en = list(initial = "Initial sample",
              final = "Analysis sample", excluded = "Excluded",
              remaining = "Remaining", yes = "Yes", no = "No",
              count = "n = ", linked = "Linked",
              notLinked = "Not linked", sampled = "Random sample",
              notSampled = "Not sampled"),
    de = list(initial = "Ausgangsstichprobe",
              final = "Auswertungsstichprobe", excluded = "Ausgeschlossen",
              remaining = "Verbleibend", yes = "Ja", no = "Nein",
              count = "n = ", linked = "Verkn\u00fcpft",
              notLinked = "Nicht verkn\u00fcpft", sampled = "Zufallsstichprobe",
              notSampled = "Nicht gezogen"),
    fr = list(initial = "\u00c9chantillon initial",
              final = "\u00c9chantillon d'analyse", excluded = "Exclus",
              remaining = "Restants", yes = "Oui", no = "Non",
              count = "n = ", linked = "Appari\u00e9s",
              notLinked = "Non appari\u00e9s",
              sampled = "\u00c9chantillon al\u00e9atoire",
              notSampled = "Non tir\u00e9s")
  )
  out <- sets[[language]]

  overrides <- list(...)
  if (length(overrides)) {
    nms <- names(overrides)
    if (is.null(nms) || any(!nzchar(nms))) {
      stop("All label overrides must be named.", call. = FALSE)
    }
    unknown <- setdiff(nms, names(out))
    if (length(unknown)) {
      stop(sprintf("Unknown label(s): %s.", paste(unknown, collapse = ", ")),
           call. = FALSE)
    }
    for (nm in nms) .checkCharacterScalar(overrides[[nm]], nm, allowEmpty = TRUE)
    out[nms] <- overrides
  }
  structure(out, class = "CohortFlowLabels")
}

#' @export
print.CohortFlowLabels <- function(x, ...) {
  cat("<CohortFlowLabels>\n")
  z <- data.frame(label = names(x), text = unlist(x, use.names = FALSE),
                  stringsAsFactors = FALSE)
  print(z, row.names = FALSE)
  invisible(x)
}

.checkLabels <- function(labels) {
  if (is.null(labels)) labels <- getOption("cohortFlow.labels", flowLabels())
  if (is.list(labels) && !inherits(labels, "CohortFlowLabels")) {
    labels <- do.call(flowLabels, labels)
  }
  if (!inherits(labels, "CohortFlowLabels")) {
    stop("`labels` must be created by `flowLabels()`.", call. = FALSE)
  }
  labels
}
