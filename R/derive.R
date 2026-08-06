#' Derive variables in the current study sample
#'
#' Adds variables sequentially to the current cohort data. Later expressions
#' may refer to variables created earlier in the same call. The pronoun `.data`
#' always refers to the current data frame. Either all derivations are applied,
#' or none are applied if an expression fails.
#'
#' @param x `CohortFlow` object
#' @param ... named expressions used to create or replace variables
#'
#' @return updated `CohortFlow` object, invisibly
#' @export
#'
#' @examples
#' fc <- cohortFlow(data.frame(x = 1:3)) |>
#'   derive(x2 = x^2, high = x2 > 4)
derive <- function(x, ...) {
  .checkOpen(x)
  exprs <- as.list(substitute(list(...)))[-1L]
  if (!length(exprs)) return(invisible(x))

  nms <- names(exprs)
  if (is.null(nms) || any(!nzchar(nms))) {
    stop("All expressions in `derive()` must be named.", call. = FALSE)
  }
  if (anyDuplicated(nms)) {
    stop("Names in `derive()` must be unique within a call.", call. = FALSE)
  }
  if (".data" %in% nms) {
    stop("`.data` is reserved and cannot be derived.", call. = FALSE)
  }
  if (!is.null(x$id) && x$id %in% nms) {
    stop("The identifier column cannot be replaced by `derive()`.",
         call. = FALSE)
  }

  data <- x$data
  steps <- x$steps
  n <- nrow(data)
  mask <- list2env(as.list(data), parent = parent.frame())
  mask$.data <- data

  for (i in seq_along(exprs)) {
    value <- eval(exprs[[i]], envir = mask)
    if (is.null(value) || (!is.atomic(value) && !is.list(value)) ||
        !is.null(dim(value)) || !(length(value) %in% c(1L, n))) {
      stop(sprintf("`%s` must be a one-dimensional vector of length 1 or nrow(data).",
                   nms[i]), call. = FALSE)
    }
    if (!n && length(value) == 1L) value <- value[FALSE]

    data[[nms[i]]] <- value
    assign(nms[i], data[[nms[i]]], envir = mask)
    mask$.data <- data
    steps[[length(steps) + 1L]] <- .newStep(
      step = length(steps), type = "derive", label = nms[i],
      criterion = .captureExpr(exprs[[i]]), nIn = n,
      nRemaining = n
    )
  }

  x$data <- data
  x$steps <- steps
  invisible(x)
}
