#' Exclude observations from a cohort flow
#'
#' Evaluates an exclusion condition against the current study sample, removes
#' matching rows, and records the criterion and resulting counts. Missing
#' conditions may be kept, removed, or treated as an error.
#'
#' @param x `CohortFlow` object
#' @param condition unquoted logical expression evaluated in the current study
#'   sample; the pronoun `.data` refers to the whole data frame. For
#'   [exclude()], `TRUE` identifies observations to remove
#' @param label character scalar describing the criterion; by default, the
#'   captured condition is used
#' @param note optional character vector with notes for the step
#' @param na handling of missing values in `condition`: keep, remove, or error
#'
#' @return updated `CohortFlow` object
#' @export
#'
#' @examples
#' cohortFlow(data.frame(age = c(12, 22, 35))) |>
#'   exclude(age < 18, label = "Younger than 18 years")
exclude <- function(x, condition, label = NULL, note = NULL,
                               na = c("keep", "remove", "error")) {
  if (missing(condition)) {
    stop("`condition` is required.", call. = FALSE)
  }
  .addFilter(x, substitute(condition), parent.frame(), label, note,
             match.arg(na), type = "exclude", removeOnTrue = TRUE)
}

#' Restrict a cohort flow to observations meeting a criterion
#'
#' The inclusion counterpart of [exclude()]. Rows for which `condition` is not
#' `TRUE` leave the cohort. Missing values are handled explicitly rather than
#' by negating the condition, because `include(!is.na(x))` and
#' `exclude(is.na(x))` differ once `NA` enters the criterion itself.
#'
#' @param x `CohortFlow` object
#' @param condition unquoted logical expression; `TRUE` identifies observations
#'   to keep
#' @param label character scalar describing the criterion; by default, the
#'   captured condition is used
#' @param note optional character vector with notes for the step
#' @param na handling of missing values in `condition`: keep, remove, or error
#'
#' @return updated `CohortFlow` object
#' @export
#'
#' @examples
#' cohortFlow(data.frame(age = c(12, 22, NA))) |>
#'   include(age >= 18, label = "Adults", na = "remove")
include <- function(x, condition, label = NULL, note = NULL,
                               na = c("remove", "keep", "error")) {
  if (missing(condition)) {
    stop("`condition` is required.", call. = FALSE)
  }
  .addFilter(x, substitute(condition), parent.frame(), label, note,
             match.arg(na), type = "include", removeOnTrue = FALSE)
}

.addFilter <- function(x, expr, env, label, note, na, type, removeOnTrue) {
  .checkOpen(x)
  if (is.null(label)) label <- .captureExpr(expr)
  .checkCharacterScalar(label, "label")
  note <- .checkNote(note)

  # For include(), "remove" means "drop rows whose condition is NA", so the
  # missing values must be turned into FALSE before the index is inverted.
  hit <- .logicalIndex(expr, x$data, env,
                       if (removeOnTrue) na else .flipNa(na))
  idx <- if (removeOnTrue) hit$idx else !hit$idx

  nIn <- nrow(x$data)
  nRemoved <- sum(idx)
  pct <- .safePct(nRemoved, nIn)
  newData <- x$data[!idx, , drop = FALSE]
  step <- .newStep(
    step = length(x$steps), type = type, label = label, note = note,
    criterion = .captureExpr(expr), nIn = nIn, nEvent = nRemoved,
    nMissing = sum(hit$missing), nRemoved = nRemoved,
    nRemaining = nrow(newData), pctEvent = pct, pctRemoved = pct,
    eventOnYes = removeOnTrue, idsEvent = .eventIds(x, idx)
  )
  .addStep(x, step, newData, idx)
}

.flipNa <- function(na) {
  switch(na, keep = "remove", remove = "keep", error = "error")
}

#' Exclude observations with an itemised list of reasons
#'
#' @param x `CohortFlow` object
#' @param ... named logical expressions, one per reason; `TRUE` identifies
#'   observations to remove
#' @param label character scalar used as the title of the exclusion box
#' @param note optional character vector with notes for the step
#' @param overlap how observations meeting several reasons are counted:
#'   `"first"` attributes each observation to the first matching reason,
#'   `"any"` counts it under every reason it meets
#' @param na handling of missing values in the reasons: keep, remove, or error
#'
#' @details
#' The total removed is the number of observations meeting at least one reason,
#' regardless of `overlap`. With `overlap = "any"` the individual counts can
#' therefore add up to more than the total.
#'
#' @return updated `CohortFlow` object
#' @export
#'
#' @examples
#' cohortFlow(data.frame(age = c(12, 22, 35), consent = c(TRUE, FALSE, TRUE))) |>
#'   excludeReasons(
#'     "Younger than 18 years" = age < 18,
#'     "No consent" = !consent
#'   )
excludeReasons <- function(x, ..., label = "Excluded", note = NULL,
                                      overlap = c("first", "any"),
                                      na = c("keep", "remove", "error")) {
  .checkOpen(x)
  overlap <- match.arg(overlap)
  na <- match.arg(na)
  .checkCharacterScalar(label, "label")
  note <- .checkNote(note)

  labelKey <- if (missing(label)) "excluded" else NA_character_

  exprs <- as.list(substitute(list(...)))[-1L]
  if (!length(exprs)) {
    stop("`excludeReasons()` needs at least one reason.", call. = FALSE)
  }
  nms <- names(exprs)
  if (is.null(nms) || any(!nzchar(nms))) {
    stop("All reasons in `excludeReasons()` must be named.", call. = FALSE)
  }
  if (anyDuplicated(nms)) {
    stop("Reason names must be unique within a call.", call. = FALSE)
  }

  env <- parent.frame()
  nIn <- nrow(x$data)
  evaluated <- lapply(exprs, .logicalIndex, data = x$data, env = env, na = na,
                      what = "reason")
  hits <- lapply(evaluated, `[[`, "idx")
  missing <- lapply(evaluated, `[[`, "missing")
  idx <- Reduce(`|`, hits, right = FALSE)

  counted <- if (overlap == "first") {
    taken <- logical(nIn)
    lapply(hits, function(h) {
      new <- h & !taken
      taken <<- taken | h
      new
    })
  } else {
    hits
  }

  reasons <- data.frame(
    reason = nms,
    n = vapply(counted, sum, integer(1)),
    pct = vapply(counted, function(h) .safePct(sum(h), nIn), numeric(1)),
    nMissing = vapply(missing, sum, integer(1)),
    stringsAsFactors = FALSE
  )
  rownames(reasons) <- NULL

  nRemoved <- sum(idx)
  pct <- .safePct(nRemoved, nIn)
  newData <- x$data[!idx, , drop = FALSE]
  step <- .newStep(
    step = length(x$steps), type = "reasons", label = label, note = note,
    criterion = paste(vapply(exprs, .captureExpr, character(1)),
                      collapse = " | "),
    nIn = nIn, nEvent = nRemoved, nMissing = sum(Reduce(`|`, missing)),
    nRemoved = nRemoved,
    nRemaining = nrow(newData), pctEvent = pct, pctRemoved = pct,
    eventOnYes = TRUE, idsEvent = .eventIds(x, idx), reasons = reasons,
    labelKey = labelKey
  )
  .addStep(x, step, newData, idx)
}

#' Reasons recorded by excludeReasons()
#'
#' @param x `CohortFlow` object
#' @param step optional step number; by default all reason steps are returned
#'
#' @return data frame with columns `step`, `reason`, `n`, `pct` and
#'   `nMissing`, the number of observations for which the reason was `NA`
#' @export
flowReasons <- function(x, step = NULL) {
  .checkFlow(x)
  keep <- Filter(function(s) !is.null(s$reasons), x$steps)
  if (!length(keep)) {
    return(data.frame(step = integer(0), reason = character(0),
                      n = integer(0), pct = numeric(0),
                      nMissing = integer(0),
                      stringsAsFactors = FALSE))
  }
  out <- do.call(rbind, lapply(keep, function(s) {
    cbind(step = s$step, s$reasons, stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  if (!is.null(step)) {
    .checkWholeNumber(step, "step")
    out <- out[out$step == step, , drop = FALSE]
    rownames(out) <- NULL
  }
  out
}
