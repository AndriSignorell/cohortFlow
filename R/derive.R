#' Derive variables in the current study sample
#'
#' @param .flow `CohortFlow` object; the name starts with a dot so that a
#'   variable called `x` can be derived
#' @param ... named expressions used to create or replace variables
#'
#' @details
#' Adds variables sequentially to the current cohort data. Later expressions
#' may refer to variables created earlier in the same call. The pronoun `.data`
#' always refers to the current data frame. Either all derivations are applied,
#' or none are applied if an expression fails.
#'
#' @return updated `CohortFlow` object
#' @export
#'
#' @examples
#' cohortFlow(data.frame(x = 1:3)) |>
#'   derive(x2 = x^2, high = x2 > 4)
derive <- function(.flow, ...) {
  .checkOpen(.flow, ".flow")
  exprs <- as.list(substitute(list(...)))[-1L]
  if (!length(exprs)) return(.flow)

  nms <- names(exprs)
  if (is.null(nms) || any(!nzchar(nms))) {
    stop("All expressions in `derive()` must be named.", call. = FALSE)
  }
  if (anyDuplicated(nms)) {
    stop("Names in `derive()` must be unique within a call.", call. = FALSE)
  }
  .checkReserved(nms)
  if (!is.null(.flow$id) && .flow$id %in% nms) {
    stop("The identifier column cannot be replaced by `derive()`.",
         call. = FALSE)
  }

  data <- .flow$data
  n <- nrow(data)
  mask <- .dataMask(data, parent.frame())
  steps <- .flow$steps

  for (i in seq_along(exprs)) {
    value <- eval(exprs[[i]], envir = mask)
    if (is.null(value) || (!is.atomic(value) && !is.list(value)) ||
        !is.null(dim(value)) || !(length(value) %in% c(1L, n))) {
      stop(sprintf("`%s` must be a one-dimensional vector of length 1 or nrow(data).",
                   nms[i]), call. = FALSE)
    }
    if (!n && length(value) == 1L) value <- value[FALSE]

    existed <- nms[i] %in% names(data)
    changed <- if (existed && isTRUE(.flow$history)) {
      stats::setNames(list(data[[nms[i]]]), nms[i])
    } else NULL
    data[[nms[i]]] <- value
    assign(nms[i], data[[nms[i]]], envir = mask)
    mask$.data <- data
    steps[[length(steps) + 1L]] <- .newStep(
      step = length(steps), type = "derive", label = nms[i],
      criterion = .captureExpr(exprs[[i]]), nIn = n, nRemoved = 0L,
      nRemaining = n, pctRemoved = 0,
      addedCols = if (!existed && isTRUE(.flow$history)) nms[i] else NULL,
      changedCols = changed
    )
  }

  .flow$data <- data
  .flow$steps <- steps
  .flow
}
