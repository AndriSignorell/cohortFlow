test_that("exclusions preserve the count invariant", {
  x <- cohortFlow(data.frame(id = 1:5, age = c(12, 18, 25, NA, 60)),
                  id = "id") |>
    exclude(age < 18, na = "keep")

  s <- flowSteps(x)
  e <- s[s$type == "exclude", ]
  expect_equal(e$nIn, e$nRemoved + e$nRemaining)
  expect_equal(flowData(x)$id, 2:5)
})

test_that("a branch continues only along no", {
  x <- cohortFlow(data.frame(id = 1:4,
                             branch = c(TRUE, FALSE, FALSE, FALSE),
                             remove = c(TRUE, TRUE, FALSE, FALSE)),
                  id = "id") |>
    branch(branch, yes = "Side", no = "Continue") |>
    exclude(remove)

  expect_equal(flowData(x)$id, c(3L, 4L))
  s <- flowSteps(x)
  b <- s[s$type == "branch", ]
  e <- s[s$type == "exclude", ]
  expect_equal(c(b$nYes, b$nNo), c(1, 3))
  expect_equal(c(e$nIn, e$nRemoved, e$nRemaining), c(3, 1, 2))
  expect_equal(s$type, c("start", "branch", "exclude"))
})

test_that("cohort flows have ordinary copy semantics", {
  x <- cohortFlow(data.frame(id = 1:3))
  y <- exclude(x, id == 1)

  expect_equal(nrow(flowData(x)), 3L)
  expect_equal(nrow(flowData(y)), 2L)
})

test_that("derive is sequential and atomic", {
  x <- cohortFlow(data.frame(a = 1:3))
  y <- derive(x, b = a + 1, c = .data$b + 1)
  expect_equal(flowData(y)$c, 3:5)

  expect_error(derive(x, b = a + 1, bad = stop("boom")), "boom")
  expect_equal(names(flowData(x)), "a")
  expect_equal(flowSteps(x)$type, "start")
})

test_that("conditions and identifiers are validated", {
  expect_error(
    cohortFlow(data.frame(id = c(1, 1)), id = "id"),
    "unique"
  )
  expect_error(
    exclude(cohortFlow(data.frame(a = 1:3)),
            matrix(c(TRUE, FALSE, FALSE), ncol = 1)),
    "one-dimensional"
  )
  expect_error(
    derive(cohortFlow(data.frame(id = 1:3), id = "id"), id = id + 1),
    "identifier"
  )
})

test_that("a captured default label occupies one audit row", {
  x <- cohortFlow(data.frame(a = 1:2)) |>
    exclude(
      a == 1 & a == 1 & a == 1 & a == 1 & a == 1 & a == 1 &
        a == 1 & a == 1 & a == 1 & a == 1 & a == 1 & a == 1
    )

  expect_equal(nrow(flowSteps(x)), 2L)
  expect_length(flowSteps(x)$label[2L], 1L)
})

test_that("missing conditions follow the requested policy", {
  data <- data.frame(a = c(TRUE, FALSE, NA))
  expect_equal(nrow(flowData(exclude(cohortFlow(data), a, na = "keep"))), 2L)
  expect_equal(nrow(flowData(exclude(cohortFlow(data), a, na = "remove"))), 1L)
  expect_error(exclude(cohortFlow(data), a, na = "error"), "missing")
})

test_that("empty cohorts have defined audit values", {
  x <- cohortFlow(data.frame(a = integer())) |>
    derive(b = 1) |>
    exclude(a > 0)

  expect_equal(nrow(flowData(x)), 0L)
  expect_true(all(is.na(summary(x)$cumulativeRemovedPct)))
})

test_that("decisions are terminal and outcomes sum to their parent", {
  x <- cohortFlow(data.frame(score = c(.2, .8, NA))) |>
    decide(score > .5, yes = "Positive", no = "Negative", na = "no")

  d <- flowSteps(x)
  d <- d[d$type == "decide", ]
  expect_equal(d$nIn, d$nYes + d$nNo)
  expect_error(exclude(x, score < .1), "terminal")
})

test_that("event identifiers can be audited", {
  x <- cohortFlow(data.frame(id = 11:14, remove = c(TRUE, FALSE, TRUE, FALSE)),
                  id = "id") |>
    exclude(remove)
  s <- flowSteps(x, includeIds = TRUE)
  expect_equal(s$idsEvent[[2L]], c(11L, 13L))
})

test_that("Mermaid output is chronological and preserves punctuation", {
  x <- cohortFlow(data.frame(a = c(TRUE, FALSE)), label = "A [source]") |>
    branch(a, yes = "A {yes}", no = "A [no]", label = "Split [A]") |>
    decide(a, yes = "Positive", no = "Negative")

  raw <- asMermaid(x)
  expect_match(raw, "A \\[source\\]", fixed = FALSE)
  expect_lt(regexpr("Split", raw)[1L], regexpr("Analysis sample", raw)[1L])
  expect_lt(regexpr("Analysis sample", raw)[1L], regexpr("Positive", raw)[1L])
  expect_match(asMermaid(x, fence = "quarto"), "^```\\{mermaid\\}")
})

test_that("draw.io output is UTF-8 XML and escapes labels", {
  x <- cohortFlow(data.frame(a = 1:2), label = "Grösse & Herkunft") |>
    exclude(a == 1, label = "a < 2")
  xml <- asDrawio(x)

  expect_match(xml, '^<\\?xml version="1.0" encoding="UTF-8"\\?>')
  expect_match(xml, "Grösse &amp; Herkunft", fixed = TRUE)
  expect_match(xml, "a &lt; 2", fixed = TRUE)

  skip_if_not_installed("xml2")
  expect_s3_class(xml2::read_xml(xml), "xml_document")
})
