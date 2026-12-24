#' Extract the current cohort data
#'
#' @param x `CohortFlow` object
#'
#' @return current cohort as a data frame
#' @export
flowData <- function(x) {
  .checkFlow(x)
  x$data
}

#' Extract the chronological cohort-flow audit trail
#'
#' Derivations are included as steps but do not change cohort counts. When
#' `includeIds = TRUE` and an identifier was supplied to [cohortFlow()], the
#' list column `idsEvent` contains identifiers removed or assigned to `yes`.
#'
#' `nMissing` counts the observations for which the condition of a step could
#' not be evaluated, i.e. was `NA` before the `na` argument decided about them:
#' for [excludeReasons()] those with at least one missing reason, for
#' [linkStep()] those with a missing key. It is `NA` for steps without a
#' condition.
#'
#' @param x `CohortFlow` object
#' @param includeIds logical; include event identifiers as a list column
#'
#' @return data frame with one row per recorded step
#' @export
flowSteps <- function(x, includeIds = FALSE) {
  .checkFlow(x)
  .checkFlag(includeIds, "includeIds")
  if (includeIds && is.null(x$id)) {
    stop("`includeIds = TRUE` requires an identifier column; supply `id` in `cohortFlow()`.",
         call. = FALSE)
  }

  atomicFields <- c("step", "type", "label", "note", "criterion", "nIn",
                    "nEvent", "nMissing", "nRemoved", "nRemaining", "pctEvent",
                    "pctRemoved", "yes", "no", "nYes", "nNo", "pctYes",
                    "pctNo", "terminal")
  cols <- lapply(atomicFields, function(f) {
    unlist(lapply(x$steps, function(s) s[[f]]), use.names = FALSE)
  })
  names(cols) <- atomicFields
  out <- as.data.frame(cols, stringsAsFactors = FALSE)
  rownames(out) <- NULL
  if (includeIds) {
    out$idsEvent <- I(lapply(x$steps, function(s) s$idsEvent))
  }
  out
}

#' @param row.names unused, for consistency with the generic
#' @param optional unused, for consistency with the generic
#' @param ... unused
#'
#' @rdname flowData
#' @export
as.data.frame.CohortFlow <- function(x, row.names = NULL, optional = FALSE,
                                     ...) {
  # The study sample, which is what as.data.frame() is expected to give; the
  # audit trail has its own accessor, flowSteps().
  flowData(x)
}

#' Number of observations in the current study sample
#'
#' @param object `CohortFlow` object
#' @param ... unused
#'
#' @return integer scalar
#' @export
nobs.CohortFlow <- function(object, ...) {
  .checkFlow(object)
  nrow(object$data)
}

#' Observations that left the cohort
#'
#' Returns the rows removed by one step, or by all steps, together with the
#' step number and label that removed them. Only steps that actually removed
#' observations contribute: a terminal [decide()] classifies without removing,
#' and so does [linkStep()] with `keep = "all"`. Requires `history = TRUE` in
#' [cohortFlow()].
#'
#' @param x `CohortFlow` object
#' @param step optional step number; by default all removing steps are returned
#'
#' @return data frame of removed observations with the columns `.step` and
#'   `.reason` prepended
#' @export
#'
#' @examples
#' fc <- cohortFlow(data.frame(age = c(12, 22, 35))) |>
#'   exclude(age < 18, label = "Younger than 18 years")
#' flowExcluded(fc)
flowExcluded <- function(x, step = NULL) {
  .checkFlow(x)
  if (!isTRUE(x$history)) {
    stop("`flowExcluded()` requires `history = TRUE` in `cohortFlow()`.",
         call. = FALSE)
  }
  steps <- x$steps
  if (!is.null(step)) {
    .checkWholeNumber(step, "step")
    hit <- vapply(steps, function(s) identical(s$step, as.integer(step)),
                  logical(1))
    if (!any(hit)) stop("Unknown step number.", call. = FALSE)
    steps <- steps[hit]
  }
  parts <- lapply(steps, function(s) {
    if (is.null(s$removed) || !nrow(s$removed)) return(NULL)
    cbind(.step = s$step, .reason = s$label, s$removed,
          stringsAsFactors = FALSE)
  })
  parts <- Filter(Negate(is.null), parts)
  if (!length(parts)) {
    # An empty result keeps the same shape as a non-empty one.
    return(cbind(.step = integer(0), .reason = character(0),
                 x$data[0, , drop = FALSE], stringsAsFactors = FALSE))
  }
  out <- .rbindFill(parts)
  rownames(out) <- NULL
  out
}

# Steps taken before and after a derive() see different column sets, so the
# pieces have to be aligned before they can be stacked.
.rbindFill <- function(parts) {
  nms <- unique(unlist(lapply(parts, names), use.names = FALSE))
  for (nm in nms) {
    has <- vapply(parts, function(d) nm %in% names(d), logical(1))
    cls <- unique(lapply(parts[has], function(d) class(d[[nm]])))
    # Avoid exposing date/time offsets when a column changes class.
    temporal <- any(vapply(cls, function(z)
      any(z %in% c("Date", "POSIXt")), logical(1)))
    if (length(cls) > 1L && temporal) {
      parts[has] <- lapply(parts[has], function(d) {
        d[[nm]] <- as.character(d[[nm]])
        d
      })
    }
    proto <- parts[[which(has)[1L]]][[nm]]
    parts <- lapply(parts, function(d) {
      if (!nm %in% names(d)) {
        d[[nm]] <- proto[rep(NA_integer_, nrow(d))]
      } else if (length(cls) > 1L && is.factor(d[[nm]])) {
        # The column changed its type along the way: keep labels, not codes.
        d[[nm]] <- as.character(d[[nm]])
      }
      d
    })
  }
  do.call(rbind, lapply(parts, function(d) d[nms]))
}

#' Undo the most recent steps
#'
#' @param x `CohortFlow` object
#' @param n number of steps to remove
#'
#' @details
#' Rewinds the flow to the state before the last `n` steps, including the study
#' sample itself. Requires `history = TRUE` in [cohortFlow()]. A terminal
#' decision is reopened when it is undone.
#'
#' @return updated `CohortFlow` object
#' @export
#'
#' @examples
#' fc <- cohortFlow(data.frame(age = c(12, 22, 35))) |>
#'   exclude(age < 18)
#' nobs(undo(fc))
undo <- function(x, n = 1L) {
  .checkFlow(x)
  .checkWholeNumber(n, "n", minimum = 1L)
  if (!isTRUE(x$history)) {
    stop("`undo()` requires `history = TRUE` in `cohortFlow()`.", call. = FALSE)
  }
  if (n > length(x$steps) - 1L) {
    stop("Cannot undo the initial population.", call. = FALSE)
  }
  target <- length(x$steps) - as.integer(n) + 1L
  for (k in rev(seq(target, length(x$steps)))) {
    x$data <- .undoStep(x$data, x$steps[[k]])
  }
  x$steps <- x$steps[seq_len(target - 1L)]
  x$terminal <- any(vapply(x$steps, function(s) isTRUE(s$terminal),
                           logical(1)))
  x
}
