d <- data.frame(x = 1:3)

test_that("derive adds variables sequentially", {
  fc <- derive(cohortFlow(d), x2 = x^2, high = x2 > 4)
  expect_equal(flowData(fc)$x2, c(1, 4, 9))
  expect_equal(flowData(fc)$high, c(FALSE, FALSE, TRUE))
  expect_equal(sum(flowSteps(fc)$type == "derive"), 2L)
})

test_that("derive is atomic", {
  f0 <- cohortFlow(d)
  f1 <- tryCatch(derive(f0, a = 1, b = stop("boom")), error = function(e) f0)
  expect_equal(names(flowData(f1)), "x")
})

test_that("derive validates names and values", {
  expect_error(derive(cohortFlow(d), x^2), "named")
  expect_error(derive(cohortFlow(d), a = 1, a = 2), "unique")
  expect_error(derive(cohortFlow(d), .data = 1), "reserved")
  expect_error(derive(cohortFlow(d), a = 1:2), "length 1")
  expect_error(derive(cohortFlow(d), a = matrix(1:3)), "one-dimensional")
  expect_error(derive(cohortFlow(data.frame(id = 1:3), id = "id"), id = 1),
               "identifier")
})

test_that("derive does not change the cohort size", {
  fc <- derive(cohortFlow(d), z = x * 2)
  expect_equal(nobs(fc), 3L)
  expect_equal(flowSteps(fc)$nRemoved[2], 0L)
})

test_that("a variable named x can be replaced and created", {
  fc <- cohortFlow(d) |> derive(x = x * 2)
  expect_equal(flowData(fc)$x, c(2, 4, 6))
  expect_equal(flowData(undo(fc)), d)
  expect_equal(flowData(derive(cohortFlow(data.frame(a = 1:2)), x = a + 1))$x,
               c(2, 3))
  expect_error(derive(d, z = 1), "`.flow` must be a valid", fixed = TRUE)
})
