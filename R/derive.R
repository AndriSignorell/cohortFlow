#' Derive variables in the current study sample
#'
#' Adds variables sequentially to the current cohort data. Later expressions
#' may refer to variables created earlier in the same call. The pronoun `.data`
#' refers to the current data frame and is useful inside a base R pipe.
#'
#' @param x A `CohortFlow` object.
#' @param ... Named expressions used to create or replace variables.
#'
#' @return `x`, invisibly, allowing use with `|>`.
#' @export
#'
#' @examples
#' fc <- cohort_flow(data.frame(x = 1:3)) |>
#'   derive(x2 = x^2, high = x2 > 4)
derive <- function(x, ...) {
  .check_open(x)
  exprs <- as.list(substitute(list(...)))[-1L]
  if (!length(exprs)) return(invisible(x))
  nms <- names(exprs)
  if (is.null(nms) || any(!nzchar(nms))) {
    stop("All expressions in `derive()` must be named.", call. = FALSE)
  }

  data <- x$data
  mask <- list2env(as.list(data), parent = parent.frame())
  mask$.data <- data
  for (i in seq_along(exprs)) {
    value <- eval(exprs[[i]], envir = mask)
    if (!(length(value) %in% c(1L, nrow(data)))) {
      stop(sprintf("`%s` must have length 1 or nrow(data).", nms[i]),
           call. = FALSE)
    }
    data[[nms[i]]] <- value
    assign(nms[i], value, envir = mask)
    mask$.data <- data
    x$history[[length(x$history) + 1L]] <- list(
      type = "derive", variable = nms[i],
      expression = .capture_expr(exprs[[i]])
    )
  }
  x$data <- data
  invisible(x)
}

#' @rdname derive
#' @export
mutate_flow <- derive
