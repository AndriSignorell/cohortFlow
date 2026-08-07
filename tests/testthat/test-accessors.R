d <- data.frame(id = 1:5, age = c(10, 20, 30, 40, 50))
fc <- exclude(cohortFlow(d, id = "id"), age < 18, label = "Underage")

test_that("flowSteps returns one row per step with stable columns", {
  z <- flowSteps(fc)
  expect_equal(nrow(z), 2L)
  expect_equal(z$step, c(0L, 1L))
  expect_type(z$label, "character")
  expect_type(z$terminal, "logical")
  expect_null(z$idsEvent)
})

test_that("includeIds requires an identifier column", {
  expect_error(flowSteps(exclude(cohortFlow(d), age < 18), includeIds = TRUE),
               "identifier")
  expect_equal(flowSteps(fc, includeIds = TRUE)$idsEvent[[2]], 1L)
})

test_that("summary adds cumulative attrition", {
  s <- summary(fc)
  expect_equal(s$cumulativeRemoved, c(0L, 1L))
  expect_equal(s$cumulativeRemovedPct, c(0, 20))
})

test_that("as.data.frame returns the study sample and nobs its size", {
  expect_identical(as.data.frame(fc), flowData(fc))
  expect_equal(nobs(fc), 4L)
})

test_that("misspelled arguments are rejected rather than swallowed", {
  expect_error(exclude(cohortFlow(d), age < 18, lable = "typo"), "nused argument")
  expect_error(takeSample(cohortFlow(d), n = 1, seeed = 1), "nused argument")
})

test_that("attritionTable drops derivations and can be formatted", {
  fd <- derive(fc, z = age * 2)
  tab <- attritionTable(fd)
  expect_equal(nrow(tab), 2L)
  expect_true(all(c("nIn", "nRemoved", "nRemaining") %in% names(tab)))
  expect_type(attritionTable(fd, format = TRUE)$nIn, "character")
  expect_false("pctRemoved" %in% names(attritionTable(fd, showPercent = FALSE)))
})

test_that("accessors reject foreign objects", {
  expect_error(flowData(structure(list(), class = "CohortFlow")), "valid")
  expect_error(exclude(structure(list(), class = "CohortFlow"), TRUE), "valid")
})
