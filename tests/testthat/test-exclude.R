d <- data.frame(id = 1:4, age = c(10, 15, 20, 25),
                consent = c(TRUE, TRUE, FALSE, TRUE))

test_that("exclude removes matching rows and records the criterion", {
  fc <- exclude(cohortFlow(d, id = "id"), age < 18, label = "Underage")
  expect_equal(nobs(fc), 2L)
  z <- flowSteps(fc)
  expect_equal(z$criterion[2], "age < 18")
  expect_equal(z$label[2], "Underage")
  expect_equal(z$nRemoved[2], 2L)
  expect_equal(flowSteps(fc, includeIds = TRUE)$idsEvent[[2]], 1:2)
})

test_that("the default label is the captured condition", {
  expect_equal(flowSteps(exclude(cohortFlow(d), age < 18))$label[2], "age < 18")
})

test_that("include is not exclude of the negated condition", {
  dn <- data.frame(a = c(1, NA, 3))
  expect_equal(nobs(include(cohortFlow(dn), a > 1, na = "remove")), 1L)
  expect_equal(nobs(include(cohortFlow(dn), a > 1, na = "keep")), 2L)
  expect_equal(nobs(exclude(cohortFlow(dn), a > 1, na = "remove")), 1L)
  expect_equal(nobs(exclude(cohortFlow(dn), a > 1, na = "keep")), 2L)
  expect_error(exclude(cohortFlow(dn), a > 1, na = "error"), "missing")
  expect_error(include(cohortFlow(dn), a > 1, na = "error"), "missing")
})

test_that("conditions see the .data pronoun and the calling environment", {
  cutoff <- 18
  expect_equal(nobs(exclude(cohortFlow(d), age < cutoff)), 2L)
  expect_equal(nobs(exclude(cohortFlow(d), .data$age < 18)), 2L)
  f <- function(fc) exclude(fc, age < cutoff)
  expect_equal(nobs(f(cohortFlow(d))), 2L)
})

test_that("conditions must be logical and of the right length", {
  expect_error(exclude(cohortFlow(d), age), "logical")
  expect_error(exclude(cohortFlow(d), c(TRUE, FALSE)), "one per row")
  expect_error(exclude(cohortFlow(d)), "required")
})

test_that("excludeReasons itemises reasons without double counting", {
  fr <- excludeReasons(cohortFlow(d), "Underage" = age < 18,
                       "No consent" = !consent, overlap = "first")
  r <- flowReasons(fr)
  expect_equal(r$reason, c("Underage", "No consent"))
  expect_equal(sum(r$n), flowSteps(fr)$nRemoved[2])
  expect_equal(nobs(fr), 1L)

  fa <- excludeReasons(cohortFlow(d), "Underage" = age < 18,
                       "Anyone" = age > 0, overlap = "any")
  expect_gt(sum(flowReasons(fa)$n), flowSteps(fa)$nRemoved[2])
  expect_equal(nobs(fa), 0L)
})

test_that("excludeReasons validates its arguments", {
  expect_error(excludeReasons(cohortFlow(d)), "at least one")
  expect_error(excludeReasons(cohortFlow(d), age < 18), "named")
  expect_error(excludeReasons(cohortFlow(d), a = age < 18, a = !consent),
               "unique")
})
