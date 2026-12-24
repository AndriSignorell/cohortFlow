d <- data.frame(id = 1:4, age = c(10, 20, 30, 40))
reg <- data.frame(id = c(1, 3, 99), dose = c(5, 6, 7))

test_that("linkStep records unmatched observations as attrition", {
  fc <- linkStep(cohortFlow(d, id = "id"), reg, by = "id")
  expect_equal(nobs(fc), 2L)
  expect_equal(flowData(fc)$dose, c(5, 6))
  z <- flowSteps(fc)
  expect_equal(z$nRemoved[2], 2L)
  expect_false(z$type[2] == "exclude")
})

test_that("linkStep can keep unmatched observations", {
  fc <- linkStep(cohortFlow(d, id = "id"), reg, by = "id", keep = "all")
  expect_equal(nobs(fc), 4L)
  expect_equal(sum(is.na(flowData(fc)$dose)), 2L)
  expect_equal(flowSteps(fc)$nEvent[2], 2L)
  expect_equal(flowSteps(fc)$nRemoved[2], 0L)
})

test_that("linkStep refuses to multiply rows", {
  expect_error(linkStep(cohortFlow(d), data.frame(id = c(1, 1), z = 1:2),
                        by = "id"), "unique")
})

test_that("linkStep handles renamed keys and colliding columns", {
  other <- data.frame(pid = 1:2, age = c(99, 98))
  fc <- linkStep(cohortFlow(d), other, by = c(id = "pid"))
  expect_true("age.linked" %in% names(flowData(fc)))
  expect_equal(flowData(fc)$age, c(10, 20))
  expect_error(linkStep(cohortFlow(d), other, by = "nope"), "by")
})

test_that("keys are matched by value, not by pasted strings", {
  l <- data.frame(a = c("x", "y"), b = c("1\ry", "q"))
  r <- data.frame(a = c("x\r1", "y"), b = c("y", "q"), z = c("wrong", "right"))
  fc <- linkStep(cohortFlow(l), r, by = c("a", "b"), keep = "all")
  expect_equal(flowData(fc)$z, c(NA, "right"))
})

test_that("missing keys never match", {
  l <- data.frame(a = c(1, NA))
  r <- data.frame(a = c(NA, 1), z = c("naMatch", "hit"))
  fc <- linkStep(cohortFlow(l), r, by = "a", keep = "all")
  expect_equal(fc |> flowData() |> getElement("z"), c("hit", NA))
  expect_equal(nobs(linkStep(cohortFlow(l), r, by = "a")), 1L)
})

test_that("keys of different storage modes still match", {
  l <- data.frame(a = 1:3)
  r <- data.frame(a = c(1, 2), z = c("p", "q"))
  expect_equal(flowData(linkStep(cohortFlow(l), r, by = "a",
                                 keep = "all"))$z, c("p", "q", NA))
})

test_that("takeSample is reproducible under a user-set seed", {
  set.seed(42); a <- takeSample(cohortFlow(d, id = "id"), n = 2)
  set.seed(42); b <- takeSample(cohortFlow(d, id = "id"), n = 2)
  expect_identical(flowData(a)$id, flowData(b)$id)
  expect_equal(nobs(a), 2L)
})

test_that("takeSample draws from the global stream without reseeding it", {
  # Per the suite RNG policy the function must neither seed nor restore.
  set.seed(7)
  expected <- sort(sample.int(4, 2))
  set.seed(7)
  expect_equal(sort(match(flowData(takeSample(cohortFlow(d, id = "id"),
                                              n = 2))$id, d$id)), expected)
})

test_that("takeSample validates n and prop", {
  expect_error(takeSample(cohortFlow(d), n = 10), "exceed")
  expect_error(takeSample(cohortFlow(d)), "Exactly one")
  expect_error(takeSample(cohortFlow(d), n = 1, prop = .5), "Exactly one")
  expect_error(takeSample(cohortFlow(d), prop = 2), "between")
  expect_equal(nobs(takeSample(cohortFlow(d), prop = .5)), 2L)
})

test_that("factor keys are compared by label, never by code", {
  a <- data.frame(pid = factor(c("101", "205", "309")))
  b <- data.frame(pid = c("1", "2", "205"), dose = c(10, 20, 30))
  fc <- linkStep(cohortFlow(a), b, by = "pid")
  expect_equal(as.character(flowData(fc)$pid), "205")
  expect_equal(flowData(fc)$dose, 30)
})

test_that("incompatible key types are an error", {
  expect_error(linkStep(cohortFlow(data.frame(k = "2024-01-01")),
                        data.frame(k = as.Date("2024-01-01")), by = "k"),
               "incompatible types")
})

test_that("prop is not subject to floating-point truncation", {
  f <- cohortFlow(data.frame(a = 1:100))
  expect_equal(nobs(takeSample(f, prop = 0.29)), 29L)
  expect_equal(nobs(takeSample(f, prop = 0.57)), 57L)
})
