# Regression tests from the pre-CRAN review of 0.3.0.
# Contract: match factors by label, retain row names, and reject
# collisions with audit columns before any data can be lost.

test_that("linkStep matches labels in either direction, independent of factor codes", {
  for (factor_left in c(TRUE, FALSE)) {
    key <- c("A", "B")
    lhs <- if (factor_left) factor(key) else key
    rhs <- if (factor_left) rev(key) else factor(rev(key))
    f <- cohortFlow(data.frame(k = lhs)) |>
      linkStep(data.frame(k = rhs, value = 2:1), by = "k")
    expect_identical(flowData(f)$value, 1:2)
  }
})

test_that("factor codes never match unrelated character IDs", {
  f <- cohortFlow(data.frame(k = c("1", "2"))) |>
    linkStep(data.frame(k = factor(c("A", "B"))), by = "k")
  expect_equal(nobs(f), 0L)
})

test_that("automatic relabelling preserves the last step denominator", {
  f <- cohortFlow(data.frame(id = 1:4)) |> exclude(id == 1)
  expect_equal(attritionTable(f)$pctRemaining[2], 75)
  for (style in c("consort", "diamond")) {
    diagram <- asMermaid(f, style = style, showPercent = TRUE,
                         finalNode = "auto", percentBasis = "step")
    expect_match(diagram, "75.0%", fixed = TRUE)
  }
})

test_that("CONSORT reports which criterion removed participants", {
  f <- cohortFlow(data.frame(age = c(14, 24))) |>
    exclude(age < 18, label = "Under 18")
  expect_match(asMermaid(f, style = "consort"), "Under 18", fixed = TRUE)
})

test_that("undo restores user-specified row names as well as values", {
  d <- data.frame(id = 1:3, row.names = c("a", "b", "c"))
  restored <- cohortFlow(d) |> exclude(id == 2) |> undo() |> flowData()
  expect_identical(restored, d)
})

test_that("audit column collisions are rejected explicitly", {
  for (nm in c(".step", ".reason")) {
    d <- data.frame(id = 1:2)
    d[[nm]] <- "original"
    expect_error(cohortFlow(d) |> exclude(id == 1) |> flowExcluded(),
                 "reserved|collision|conflict|already exists")
  }
})
