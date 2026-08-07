d <- data.frame(id = 1:4, score = c(.1, .6, .7, .2), arm = c("A", "B", "A", "B"))

test_that("branch continues along the no path", {
  fc <- branch(cohortFlow(d, id = "id"), arm == "B", yes = "Arm B",
               no = "Arm A")
  expect_equal(nobs(fc), 2L)
  z <- flowSteps(fc)
  expect_equal(z$nYes[2], 2L)
  expect_equal(z$type[2], "branch")
  expect_false(z$terminal[2])
})

test_that("decide is terminal and keeps every observation", {
  fc <- decide(cohortFlow(d), score > .5, yes = "Positive", no = "Negative",
               outcome = "result")
  expect_equal(nobs(fc), 4L)
  expect_true(fc$terminal)
  expect_s3_class(flowData(fc)$result, "factor")
  expect_equal(levels(flowData(fc)$result), c("Positive", "Negative"))
  expect_error(exclude(fc, score > 0), "terminal")
  expect_error(derive(fc, z = 1), "terminal")
})

test_that("decision arguments are validated", {
  expect_error(decide(cohortFlow(d), score > .5, yes = "a", no = "a"),
               "different")
  expect_error(branch(cohortFlow(d), yes = "a", no = "b"), "required")
  expect_error(decide(cohortFlow(d), score > .5, yes = "a", no = "b",
                      outcome = ".data"), "reserved")
  expect_error(decide(cohortFlow(d, id = "id"), score > .5, yes = "a",
                      no = "b", outcome = "id"), "identifier")
  expect_error(decide(cohortFlow(d), score > .5, yes = "a", no = "b",
                      outcome = "arm"), "already exists")
  expect_error(branch(cohortFlow(d), score > .5, yes = "a", no = "b",
                      outcome = "grp"), "nused argument")
})
