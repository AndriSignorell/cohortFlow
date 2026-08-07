#' Labels used in diagrams and tables
#'
#' Collects every user-visible string that the exporters would otherwise
#' hard-code, so that diagrams can be produced in a language other than
#' English. Individual entries can be overridden; unnamed defaults are taken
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
    en = list(final = "Analysis sample", excluded = "Excluded",
              remaining = "Remaining", yes = "Yes", no = "No",
              count = "n = ", notLinked = "Not linked",
              notSampled = "Not sampled", derived = "Derived variables"),
    de = list(final = "Auswertungsstichprobe", excluded = "Ausgeschlossen",
              remaining = "Verbleibend", yes = "Ja", no = "Nein",
              count = "n = ", notLinked = "Nicht verkn\u00fcpft",
              notSampled = "Nicht gezogen", derived = "Abgeleitete Variablen"),
    fr = list(final = "\u00c9chantillon d'analyse", excluded = "Exclus",
              remaining = "Restants", yes = "Oui", no = "Non",
              count = "n = ", notLinked = "Non appari\u00e9s",
              notSampled = "Non tir\u00e9s", derived = "Variables d\u00e9riv\u00e9es")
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
