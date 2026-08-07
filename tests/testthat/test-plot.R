d <- data.frame(id = 1:10, age = c(rep(10, 3), rep(30, 7)),
                consent = rep(c(TRUE, FALSE), 5))

test_that("plot draws without warnings in both styles", {
  fc <- cohortFlow(d, id = "id") |>
    excludeReasons("Underage" = age < 18, "No consent" = !consent) |>
    branch(age > 20, yes = "Side", no = "Main")
  pdf(NULL)
  on.exit(dev.off())
  expect_silent(plot(fc))
  expect_silent(plot(fc, style = "consort", showPercent = TRUE))
  expect_silent(plot(cohortFlow(d)))
  expect_type(plot(fc), "list")
})

test_that("plot validates its colour argument", {
  pdf(NULL)
  on.exit(dev.off())
  expect_error(plot(cohortFlow(d), col = c("#ffffff")), "named")
  expect_error(plot(cohortFlow(d), col = c(nope = "#ffffff")), "named")
  expect_silent(plot(cohortFlow(d), col = c(keep = "#ffffff")))
})

test_that("border = NA keeps the arrows visible", {
  fc <- exclude(cohortFlow(d), age < 18)
  pdf(NULL)
  on.exit(dev.off())
  expect_silent(plot(fc, border = NA))
  expect_silent(plot(fc, border = NA, arrowCol = "black"))
})
