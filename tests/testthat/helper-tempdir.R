# Small stand-in so the tests do not depend on withr.
withr_tempdir <- function() {
  p <- file.path(tempdir(), paste0("cf-", sample.int(1e6, 1)))
  dir.create(p, showWarnings = FALSE, recursive = TRUE)
  p
}
