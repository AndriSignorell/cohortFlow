d <- data.frame(id = 1:10, age = c(rep(10, 3), rep(30, 7)),
                consent = rep(c(TRUE, FALSE), 5))
fc <- exclude(cohortFlow(d, id = "id"), age < 18, label = "Underage")

test_that("the analysis-sample box is not duplicated", {
  g <- .flowGraph(fc, .diagramOptions())
  finals <- vapply(g$nodes, function(n) n$class == "final", logical(1))
  expect_equal(sum(finals), 1L)
  expect_false(any(vapply(g$nodes, function(n) n$id == "final", logical(1))))

  g2 <- .flowGraph(fc, .diagramOptions(finalNode = "always"))
  expect_true(any(vapply(g2$nodes, function(n) n$id == "final", logical(1))))
  g3 <- .flowGraph(fc, .diagramOptions(finalNode = "never"))
  expect_equal(sum(vapply(g3$nodes, function(n) n$class == "final",
                          logical(1))), 0L)
})

test_that("node identifiers are unique in both styles", {
  big <- cohortFlow(d, id = "id") |>
    excludeReasons("Underage" = age < 18, "No consent" = !consent) |>
    branch(age > 20, yes = "Side", no = "Main")
  for (st in c("diamond", "consort")) {
    g <- .flowGraph(big, .diagramOptions(style = st))
    ids <- vapply(g$nodes, function(n) n$id, character(1))
    expect_false(anyDuplicated(ids) > 0)
  }
})

test_that("the consort style omits decision diamonds", {
  g <- .flowGraph(fc, .diagramOptions(style = "consort"))
  expect_false(any(vapply(g$nodes, function(n) n$kind == "diamond",
                          logical(1))))
})

test_that("a terminal decision is drawn after the analysis sample", {
  fd <- decide(fc, age > 25, yes = "Positive", no = "Negative")
  g <- .flowGraph(fd, .diagramOptions())
  ids <- vapply(g$nodes, function(n) n$id, character(1))
  expect_lt(match("final", ids), match("decision_2", ids))
  expect_match(asMermaid(fd), "final\\[")
})

test_that("draw.io labels are escaped for XML and for HTML", {
  ee <- exclude(cohortFlow(data.frame(a = 1:3)), a < 2, label = 'A < B & "q"')
  xml <- asDrawio(ee)
  expect_true(grepl("&amp;lt;", xml, fixed = TRUE))
  expect_true(grepl("&lt;br&gt;", xml, fixed = TRUE))
  expect_false(grepl('value="[^"]*\n', xml))
  skip_if_not_installed("xml2")
  expect_s3_class(xml2::read_xml(xml), "xml_document")
})

test_that("geometry never uses scientific notation", {
  expect_false(grepl("e\\+", asDrawio(fc, yStart = 1e5)))
})

test_that("mermaid and dot escape their own metacharacters", {
  ee <- exclude(cohortFlow(data.frame(a = 1:3)), a < 2, label = 'A < B & "q"')
  expect_true(grepl("&lt;", asMermaid(ee), fixed = TRUE))
  expect_true(grepl('\\"q', asDot(ee), fixed = TRUE))
  expect_match(asMermaid(ee, fence = "quarto"), "^```\\{mermaid\\}")
})

test_that("every step type survives every exporter", {
  set.seed(1)
  dd <- data.frame(id = 1:40, age = c(rep(10, 4), rep(30, 36)),
                   consent = rep(c(TRUE, TRUE, TRUE, FALSE), 10))
  reg <- data.frame(id = 1:30, dose = 1)
  big <- cohortFlow(dd, id = "id") |>
    excludeReasons("Underage" = age < 18, "No consent" = !consent) |>
    derive(z = age * 2) |>
    linkStep(reg, by = "id") |>
    takeSample(n = 2) |>
    branch(z > 40, yes = "Side arm", no = "Main arm")
  for (st in c("diamond", "consort")) {
    expect_type(asMermaid(big, style = st, showPercent = TRUE), "character")
    expect_type(asDrawio(big, style = st, showPercent = TRUE), "character")
    expect_type(asDot(big, style = st, showPercent = TRUE), "character")
  }
})

test_that("steps that remove nothing are drawn on the main path", {
  fl <- linkStep(cohortFlow(d, id = "id"), data.frame(id = 1:4, dose = 1),
                 by = "id", keep = "all")
  g <- .flowGraph(fl, .diagramOptions())
  expect_equal(length(g$nodes), 2L)
  expect_match(g$nodes[[2]]$text, "n = 6")
  expect_false(any(vapply(g$nodes, function(n) n$lane == "side", logical(1))))
})

test_that("finalNode = 'never' also suppresses the box before a decision", {
  fd <- decide(fc, age > 25, yes = "P", no = "N")
  g <- .flowGraph(fd, .diagramOptions(finalNode = "never"))
  expect_false(any(vapply(g$nodes, function(n) n$id == "final", logical(1))))
  expect_false(any(vapply(g$nodes, function(n) n$class == "final",
                          logical(1))))
})

test_that("diagram arguments are validated", {
  expect_error(asMermaid(fc, decimalMark = ",,"), "exactly one")
  expect_error(asMermaid(fc, showPercent = NA), "TRUE or FALSE")
  expect_error(asDrawio(fc, boxWidth = 0), "positive")
  expect_error(asMermaid(fc, labels = "de"), "flowLabels")
})

test_that("writers add extensions and produce no trailing blank line", {
  tmp <- withr_tempdir()
  p1 <- writeDrawio(fc, file.path(tmp, "f"))
  p2 <- writeMermaid(fc, file.path(tmp, "g"))
  p3 <- writeDot(fc, file.path(tmp, "h"))
  expect_match(p1, "[.]drawio$")
  expect_match(p2, "[.]mmd$")
  expect_match(p3, "[.]dot$")
  last <- readLines(p1, warn = FALSE)
  expect_true(nzchar(last[length(last)]))
})

nodeText <- function(x, id, ...) {
  g <- .flowGraph(x, .diagramOptions(...))
  Filter(function(n) n$id == id, g$nodes)[[1L]]$text
}

test_that("the consort style keeps the label of every step", {
  expect_match(nodeText(fc, "side_1", style = "consort"),
               "^Excluded: Underage\n")

  steps <- cohortFlow(d, id = "id") |>
    include(age >= 18, label = "Adults") |>
    linkStep(data.frame(id = 1:8), by = "id", label = "In registry") |>
    branch(consent, yes = "Arm A", no = "Arm B", label = "Consented?",
           note = "by letter")
  expect_match(nodeText(steps, "side_1", style = "consort"), "^Excluded\n")
  expect_match(nodeText(steps, "main_1", style = "consort"), "^Adults\n")
  expect_match(nodeText(steps, "side_2", style = "consort"), "^Not linked\n")
  expect_match(nodeText(steps, "main_2", style = "consort"), "^In registry\n")
  expect_match(nodeText(steps, "side_3", style = "consort"),
               "^Consented: Arm A\n.*by letter$")
  expect_match(nodeText(steps, "main_3", style = "consort"),
               "^Consented: Arm B\n")

  last <- include(cohortFlow(d), age >= 18, label = "Adults")
  expect_match(nodeText(last, "main_1", style = "consort"),
               "^Analysis sample: Adults\n")
})

test_that("the analysis sample shows the percentage of the step before it", {
  for (fn in c("auto", "always")) {
    id <- if (fn == "auto") "main_1" else "final"
    expect_match(nodeText(fc, id, showPercent = TRUE, finalNode = fn),
                 "(70.0%)", fixed = TRUE)
  }
})

test_that("mermaid edge labels are quoted", {
  expect_match(asMermaid(fc, labels = flowLabels(yes = "Yes (out)")),
               '-->|"Yes (out)"|', fixed = TRUE)
})

test_that("every line of an itemised DOT box is terminated", {
  fr <- excludeReasons(cohortFlow(d), "Underage" = age < 18,
                       "No consent" = !consent)
  expect_match(asDot(fr), 'No consent (n = 4)\\l"', fixed = TRUE)
  expect_match(asDot(fc), 'Initial sample\\nn = 10"', fixed = TRUE)
})
