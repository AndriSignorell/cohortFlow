test_that("the constructor validates its input", {
  d <- data.frame(id = 1:3, age = c(10, 20, 30))
  expect_s3_class(cohortFlow(d), "CohortFlow")
  expect_equal(nobs(cohortFlow(d)), 3L)
  expect_error(cohortFlow(list(a = 1)), "data frame")
  expect_error(cohortFlow(data.frame(id = c(1, 1)), id = "id"), "unique")
  expect_error(cohortFlow(data.frame(id = c(1, NA)), id = "id"), "unique")
  expect_error(cohortFlow(d, id = "nope"), "one column")
  expect_error(cohortFlow(stats::setNames(data.frame(1), ".data")), "reserved")
  expect_error(cohortFlow(d, label = NA_character_), "character scalar")
})

test_that("modifying functions return visibly", {
  d <- data.frame(age = c(10, 20, 30))
  expect_true(withVisible(cohortFlow(d))$visible)
  expect_true(withVisible(exclude(cohortFlow(d), age < 18))$visible)
  expect_true(withVisible(derive(cohortFlow(d), z = 1))$visible)
})

test_that("the initial step records the full population", {
  fc <- cohortFlow(data.frame(a = 1:5), label = "Source", note = c("x", "y"))
  z <- flowSteps(fc)
  expect_equal(nrow(z), 1L)
  expect_equal(z$type, "start")
  expect_equal(z$nRemaining, 5L)
  expect_equal(z$note, "x\ny")
})

test_that("an empty cohort is handled throughout", {
  f0 <- cohortFlow(data.frame(age = numeric(0), id = integer(0)), id = "id")
  expect_equal(nobs(f0), 0L)
  f1 <- exclude(f0, age < 18)
  expect_equal(nobs(f1), 0L)
  expect_true(is.na(flowSteps(f1)$pctRemoved[2]))
  expect_type(asMermaid(f1), "character")
  expect_equal(nrow(flowData(derive(f0, k = 1))), 0L)
})

test_that("reserved names are rejected wherever a column can enter", {
  f <- cohortFlow(data.frame(id = 1:2))
  for (nm in c(".data", ".step", ".reason")) {
    with <- stats::setNames(data.frame(1:2, 3:4), c("id", nm))
    expect_error(cohortFlow(with), "reserved")
    expect_error(linkStep(f, with, by = "id"), "reserved")
    expect_error(do.call(derive, stats::setNames(list(f, 1), c("", nm))),
                 "reserved")
    expect_error(decide(f, id > 1, yes = "y", no = "n", outcome = nm),
                 "reserved")
  }
})
