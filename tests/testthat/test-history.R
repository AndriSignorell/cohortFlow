d <- data.frame(id = 1:6, age = c(10, 12, 20, 30, 40, 50),
                consent = c(TRUE, TRUE, TRUE, FALSE, TRUE, FALSE))
flow <- function() {
  cohortFlow(d, id = "id") |>
    exclude(age < 18, label = "Underage") |>
    derive(z = age * 2) |>
    exclude(!consent, label = "No consent")
}

test_that("undo rewinds data and steps", {
  fc <- flow()
  expect_equal(nobs(fc), 2L)
  expect_equal(nobs(undo(fc)), 4L)
  expect_false("z" %in% names(flowData(undo(fc, 2))))
  expect_equal(length(undo(fc, 3)$steps), 1L)
  expect_error(undo(fc, 4), "initial population")
})

test_that("undo reopens a terminal decision", {
  fc <- decide(cohortFlow(d), age > 20, yes = "a", no = "b")
  expect_true(fc$terminal)
  expect_false(undo(fc)$terminal)
})

test_that("flowExcluded returns the removed rows with their reason", {
  fc <- flow()
  ex <- flowExcluded(fc)
  expect_equal(nrow(ex), 4L)
  expect_true(all(c(".step", ".reason") %in% names(ex)))
  expect_equal(sort(unique(ex$.reason)), c("No consent", "Underage"))
  expect_equal(nrow(flowExcluded(fc, step = 1)), 2L)
  expect_error(flowExcluded(fc, step = 99), "Unknown step")
})

test_that("history = FALSE disables undo and flowExcluded", {
  fc <- exclude(cohortFlow(d, history = FALSE), age < 18)
  expect_error(undo(fc), "history")
  expect_error(flowExcluded(fc), "history")
  expect_equal(nobs(fc), 4L)
})

test_that("undo reverses column changes as well as row removals", {
  fc <- cohortFlow(d, id = "id") |>
    derive(age = age * 2, z = 1) |>
    linkStep(data.frame(id = 1:3, dose = 9), by = "id")
  expect_equal(nobs(fc), 3L)
  back <- undo(fc)
  expect_equal(nobs(back), 6L)
  expect_false("dose" %in% names(flowData(back)))
  back2 <- undo(fc, 3)
  expect_equal(flowData(back2)$age, d$age)
  expect_false("z" %in% names(flowData(back2)))
  expect_equal(flowData(back2), d)
})

test_that("undo restores the original row order", {
  fc <- exclude(cohortFlow(d, id = "id"), id %in% c(2, 5))
  expect_equal(flowData(undo(fc))$id, d$id)
  expect_equal(flowData(undo(fc))$age, d$age)
})

test_that("steps that remove nothing do not appear as exclusions", {
  fd <- decide(cohortFlow(d, id = "id"), age > 25, yes = "P", no = "N")
  expect_equal(nrow(flowExcluded(fd)), 0L)
  fl <- linkStep(cohortFlow(d, id = "id"), data.frame(id = 1:3, dose = 1),
                 by = "id", keep = "all")
  expect_equal(nrow(flowExcluded(fl)), 0L)
})

test_that("an empty result has the same columns as a non-empty one", {
  full <- flowExcluded(exclude(cohortFlow(d, id = "id"), age < 18))
  empty <- flowExcluded(cohortFlow(d, id = "id"))
  expect_equal(names(empty), names(full))
  expect_equal(nrow(empty), 0L)
})

test_that("flowExcluded keeps the class of columns added along the way", {
  reg <- data.frame(id = 1:6, dt = as.Date("2024-01-01") + 0:5,
                    f = factor(letters[1:6]))
  ex <- cohortFlow(d, id = "id") |>
    exclude(age < 18) |>
    linkStep(reg, by = "id") |>
    exclude(id == 3) |>
    flowExcluded()
  expect_s3_class(ex$dt, "Date")
  expect_s3_class(ex$f, "factor")
  expect_equal(ex$dt[3], as.Date("2024-01-03"))
})

test_that("undo preserves row names", {
  x <- data.frame(a = 1:4, row.names = letters[1:4])
  expect_equal(flowData(undo(exclude(cohortFlow(x), a %in% 2:3))), x)
})
