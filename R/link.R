#' Link the cohort to a second data source
#'
#' @param x `CohortFlow` object
#' @param with data frame to link to
#' @param by character vector naming the key columns; when unnamed, the same
#'   names are used in both data frames, otherwise `c(left = "right")`
#' @param keep whether unmatched observations leave the cohort (`"matched"`) or
#'   are retained with missing values (`"all"`)
#' @param label character scalar describing the linkage
#' @param note optional character vector with notes for the step
#' @param suffix character scalar appended to columns of `with` that collide
#'   with existing column names
#'
#' @details
#' Record linkage is an attrition step in its own right: the number of
#' observations that could not be matched belongs in the flow chart. The keys
#' in `with` must be unique, so that linking cannot multiply rows and silently
#' break the audit trail; aggregate `with` beforehand if it is not.
#'
#' Keys are compared value by value rather than as pasted strings, so
#' separators inside the key cannot create false matches. An observation whose
#' key is missing in any component never matches, as in a database join.
#'
#' @return updated `CohortFlow` object
#' @export
#'
#' @examples
#' registry <- data.frame(id = c(1, 3), dose = c(10, 20))
#' cohortFlow(data.frame(id = 1:3), id = "id") |>
#'   linkStep(registry, by = "id", label = "Linked to registry")
linkStep <- function(x, with, by, keep = c("matched", "all"),
                                label = "Linked", note = NULL,
                                suffix = ".linked") {
  .checkOpen(x)
  keep <- match.arg(keep)
  .checkCharacterScalar(label, "label")
  .checkCharacterScalar(suffix, "suffix")
  note <- .checkNote(note)
  if (!is.data.frame(with)) {
    stop("`with` must be a data frame.", call. = FALSE)
  }
  .checkDataNames(with)
  if (!is.character(by) || !length(by) || anyNA(by)) {
    stop("`by` must be a character vector of key columns.", call. = FALSE)
  }

  leftKeys <- if (is.null(names(by))) by else ifelse(nzchar(names(by)),
                                                     names(by), by)
  rightKeys <- unname(by)
  if (!all(leftKeys %in% names(x$data))) {
    stop("All `by` columns must exist in the study sample.", call. = FALSE)
  }
  if (!all(rightKeys %in% names(with))) {
    stop("All `by` columns must exist in `with`.", call. = FALSE)
  }

  keys <- .keyIndex(x$data[leftKeys], with[rightKeys])
  if (anyDuplicated(keys$right[!is.na(keys$right)])) {
    stop("The keys in `with` must be unique; linking must not multiply rows.",
         call. = FALSE)
  }

  pos <- match(keys$left, keys$right)
  pos[is.na(keys$left)] <- NA_integer_
  matched <- !is.na(pos)
  newCols <- setdiff(names(with), rightKeys)
  data <- x$data
  addedCols <- character(0)
  for (nm in newCols) {
    target <- if (nm %in% names(data)) paste0(nm, suffix) else nm
    if (target %in% names(data)) {
      stop(sprintf("Column `%s` already exists; choose a different `suffix`.",
                   target), call. = FALSE)
    }
    data[[target]] <- with[[nm]][pos]
    addedCols <- c(addedCols, target)
  }

  idx <- if (keep == "matched") !matched else rep(FALSE, nrow(data))
  nIn <- nrow(data)
  nEvent <- sum(!matched)
  nRemoved <- sum(idx)
  newData <- data[!idx, , drop = FALSE]
  step <- .newStep(
    step = length(x$steps), type = "link", label = label, note = note,
    criterion = paste0("link by ", paste(leftKeys, collapse = ", ")),
    nIn = nIn, nEvent = nEvent, nRemoved = nRemoved,
    nRemaining = nrow(newData), pctEvent = .safePct(nEvent, nIn),
    pctRemoved = .safePct(nRemoved, nIn), eventOnYes = FALSE,
    idsEvent = .eventIds(x, !matched)
  )
  .addStep(x, step, newData, idx, mid = data, addedCols = addedCols)
}

#' Draw a random subsample
#'
#' @param x `CohortFlow` object
#' @param n number of observations to draw
#' @param prop proportion of the current sample to draw; exactly one of `n` and
#'   `prop` must be given
#' @param seed optional integer seed; the random number stream of the calling
#'   session is restored afterwards
#' @param label character scalar describing the step
#' @param note optional character vector with notes for the step
#'
#' @details
#' Random selection is an attrition step like any other, and reproducibility
#' requires the seed to be part of the audit trail rather than of the script
#' around it.
#'
#' @return updated `CohortFlow` object
#' @export
#'
#' @examples
#' cohortFlow(data.frame(id = 1:100), id = "id") |>
#'   takeSample(n = 10, seed = 1)
takeSample <- function(x, n = NULL, prop = NULL, seed = NULL,
                                  label = "Random sample", note = NULL) {
  .checkOpen(x)
  .checkCharacterScalar(label, "label")
  note <- .checkNote(note)
  nIn <- nrow(x$data)
  if (is.null(n) == is.null(prop)) {
    stop("Exactly one of `n` and `prop` must be given.", call. = FALSE)
  }
  if (!is.null(prop)) {
    .checkNumber(prop, "prop")
    if (prop < 0 || prop > 1) {
      stop("`prop` must lie between 0 and 1.", call. = FALSE)
    }
    n <- floor(prop * nIn)
  }
  .checkWholeNumber(n, "n")
  if (n > nIn) {
    stop("`n` must not exceed the size of the current study sample.",
         call. = FALSE)
  }

  if (!is.null(seed)) {
    .checkWholeNumber(seed, "seed", minimum = -.Machine$integer.max)
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      old <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
      on.exit(assign(".Random.seed", old, envir = globalenv()), add = TRUE)
    } else {
      on.exit(suppressWarnings(rm(".Random.seed", envir = globalenv())),
              add = TRUE)
    }
    set.seed(seed)
  }
  drawn <- sort(sample.int(nIn, n))
  idx <- rep(TRUE, nIn)
  idx[drawn] <- FALSE

  nRemoved <- sum(idx)
  newData <- x$data[!idx, , drop = FALSE]
  step <- .newStep(
    step = length(x$steps), type = "sample", label = label, note = note,
    criterion = if (is.null(seed)) sprintf("sample(n = %s)", n) else
      sprintf("sample(n = %s, seed = %s)", n, seed),
    nIn = nIn, nEvent = nRemoved, nRemoved = nRemoved,
    nRemaining = nrow(newData), pctEvent = .safePct(nRemoved, nIn),
    pctRemoved = .safePct(nRemoved, nIn), eventOnYes = FALSE,
    idsEvent = .eventIds(x, idx)
  )
  .addStep(x, step, newData, idx)
}
