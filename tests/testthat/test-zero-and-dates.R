test_that("zero exclusions do not label retained participants as excluded", {
  f <- cohortFlow(data.frame(age = 20:22))
  for (style in c("consort", "diamond")) {
    for (x in list(exclude(f, age < 18, label = "Underage"),
                   excludeReasons(f, Underage = age < 18))) {
      txt <- asMermaid(x, style = style)
      expect_match(txt, "Remaining<br/>n = 3", fixed = TRUE)
      expect_match(txt, "Underage", fixed = TRUE)
      expect_match(txt, "n = 0", fixed = TRUE)
    }
  }
})

test_that("excluded dates remain readable across a change of class", {
  dates <- c("2020-01-01", "2020-01-02", "2020-01-03")
  f <- cohortFlow(data.frame(id = 1:3, dt = dates)) |>
    exclude(id == 1) |>
    derive(dt = as.Date(dt)) |>
    exclude(id == 2)
  expect_identical(flowExcluded(f)$dt, dates[1:2])
  expect_s3_class(flowExcluded(f, step = 3)$dt, "Date")
})

test_that("finalLabel and finalNote are honoured whatever the last step was", {
  f <- cohortFlow(data.frame(id = 1:4, age = 21:24))
  last <- list(
    exclude(f, age < 18, label = "Underage", note = "checked twice"),
    excludeReasons(f, Underage = age < 18),
    include(f, age >= 18, label = "Adults"),
    linkStep(f, data.frame(id = 1:4), by = "id"),
    branch(f, age > 22, yes = "A", no = "B"),
    f
  )
  for (style in c("consort", "diamond")) {
    for (x in last) {
      txt <- asMermaid(x, style = style, finalLabel = "Final cohort",
                       finalNote = "locked")
      expect_match(txt, "Final cohort<br/>n = [24]<br/>.*locked")
    }
    expect_match(asMermaid(last[[1]], style = style, finalLabel = "Final"),
                 "Final<br/>n = 4<br/>Excluded: Underage: n = 0<br/>checked twice",
                 fixed = TRUE)
  }
})
