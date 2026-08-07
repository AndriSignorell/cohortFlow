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
  withr <- options(cohortflow.labels = flowLabels("de"))
  on.exit(options(withr))
  expect_match(asMermaid(fc), "Ausgeschlossen")
})
