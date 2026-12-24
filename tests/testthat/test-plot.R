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

test_that("long labels are wrapped and fit their boxes", {
  pdf(NULL, width = 7, height = 6)
  on.exit(dev.off())
  long <- paste("Age above 80 years at the index date or no continuous",
                "enrolment in the 12 months before the index date")
  short <- cohortFlow(data.frame(age = 1:100)) |> exclude(age > 80, label = "Old")
  wide <- cohortFlow(data.frame(age = 1:100)) |> exclude(age > 80, label = long)
  plot.new()
  for (st in c("diamond", "consort")) {
    opts <- .diagramOptions(style = st)
    a <- .plotLayout(.flowGraph(short, opts), 0.8, 0.34, 0.34)
    b <- .plotLayout(.flowGraph(wide, opts), 0.8, 0.34, 0.34)
    # Every line stays within its box.
    lineWidth <- vapply(b$lines, function(x) max(strwidth(x, "inches", b$cex)),
                        numeric(1))
    expect_true(all(lineWidth <= 0.34 * par("pin")[1]))
    expect_gt(max(lengths(b$lines)), max(lengths(a$lines)))
    expect_gt(b$cex, a$cex / 3)
  }
})

test_that("wrapping never separates a count from its value", {
  pdf(NULL)
  on.exit(dev.off())
  plot.new()
  expect_equal(.wrapText("Age (n = 53)", 0.01, 1), c("Age", "(n = 53)"))
})
