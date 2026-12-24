#' Create a cohort flow
#'
#' Creates a cohort-flow object containing the current study sample and a
#' chronological audit trail. Modifying functions return an updated copy, so
#' their result must be assigned or passed on with the base R pipe.
#'
#' With `history = TRUE` every step keeps the rows it removed and the columns
#' it added or replaced, which is what makes [undo()] and [flowExcluded()]
#' possible. The cost is bounded by the data that actually leaves the cohort,
#' not by the number of steps; set it to `FALSE` when even that is too much.
#'
#' @param data data frame containing the initial study population; the column
#'   names `.data`, `.step` and `.reason` are reserved
#' @param label character scalar used to label the initial population
#' @param note optional character vector with notes for the initial population;
#'   multiple elements are displayed on separate lines
#' @param id optional character scalar naming a unique, non-missing identifier
#'   column; event identifiers are then retained in the audit trail
#' @param history logical; keep a data snapshot per step
#'
#' @return object of class `CohortFlow`
#' @export
#'
#' @examples
#' fc <- cohortFlow(
#'   data.frame(id = 1:5, eligible = c(TRUE, TRUE, FALSE, TRUE, FALSE)),
#'   label = "Source population",
#'   id = "id"
#' ) |>
#'   exclude(!eligible, label = "Not eligible")
#' fc
cohortFlow <- function(data, label = "Initial sample", note = NULL, id = NULL,
                       history = TRUE) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }
  .checkDataNames(data)
  .checkCharacterScalar(label, "label")
  .checkFlag(history, "history")
  note <- .checkNote(note)
  labelKey <- if (missing(label)) "initial" else NA_character_

  data <- as.data.frame(data, optional = TRUE, stringsAsFactors = FALSE)
  if (!is.null(id)) {
    .checkCharacterScalar(id, "id")
    if (!id %in% names(data)) {
      stop("`id` must name one column in `data`.", call. = FALSE)
    }
    .checkIdColumn(data[[id]])
  }

  n <- nrow(data)
  start <- .newStep(
    step = 0L, type = "start", label = label, note = note,
    nIn = n, nRemoved = 0L, nRemaining = n, pctRemoved = 0,
    labelKey = labelKey
  )
  structure(
    list(data = data, id = id, initialN = n, terminal = FALSE,
         history = history, steps = list(start)),
    class = "CohortFlow"
  )
}

.checkIdColumn <- function(idValue) {
  if ((!is.atomic(idValue) && !is.factor(idValue)) ||
      !is.null(dim(idValue)) || anyNA(idValue) || anyDuplicated(idValue)) {
    stop("The identifier column must contain unique, non-missing values.",
         call. = FALSE)
  }
  invisible(idValue)
}
