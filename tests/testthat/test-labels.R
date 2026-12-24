test_that("flowLabels provides translated defaults and overrides", {
  expect_equal(flowLabels("de")$excluded, "Ausgeschlossen")
  expect_equal(flowLabels(final = "X")$final, "X")
  expect_error(flowLabels(nope = "X"), "Unknown label")
  expect_s3_class(flowLabels(), "CohortFlowLabels")
})

test_that("labels reach the exporters", {
  fc <- exclude(cohortFlow(data.frame(a = 1:3)), a < 2)
  expect_match(asMermaid(fc, labels = flowLabels("de")), "Ausgeschlossen")
  expect_match(asDot(fc, labels = flowLabels("de")), "Ausgeschlossen")
  expect_match(asDrawio(fc, labels = flowLabels("de")), "Ausgeschlossen")
})

test_that("the session default can be set through an option", {
  fc <- exclude(cohortFlow(data.frame(a = 1:3)), a < 2)
  withr <- options(cohortFlow.labels = flowLabels("de"))
  on.exit(options(withr))
  expect_match(asMermaid(fc), "Ausgeschlossen")
})

test_that("default step labels follow the language, user labels do not", {
  f <- cohortFlow(data.frame(id = 1:10)) |>
    linkStep(data.frame(id = 1:8), by = "id") |>
    excludeReasons("Odd" = id %% 2 == 1) |>
    takeSample(n = 2, label = "My sample")
  expect_equal(attritionTable(f, labels = flowLabels("de"))$label,
               c("Ausgangsstichprobe", "Verkn\u00fcpft", "Ausgeschlossen",
                 "My sample"))
  expect_match(asMermaid(f, labels = flowLabels("de")), "Ausgangsstichprobe")
  expect_no_match(asMermaid(f, labels = flowLabels("de")),
                  "Initial|Linked|Excluded")
})
