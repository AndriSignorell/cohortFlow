test_that("exclusions and terminal decisions are recorded", {
  fc <- cohort_flow(data.frame(x = 1:5)) |>
    exclude(x < 3, label = "low") |>
    derive(high = x > 4) |>
    decide(high, yes = "yes", no = "no", label = "high")
  expect_equal(nrow(flow_data(fc)), 3L)
  expect_equal(flow_log(fc)$n_removed[2], 2L)
  expect_equal(flow_decisions(fc)[[1]]$n_yes, 1L)
  expect_error(exclude(fc, x > 0), "terminal decision")
})

test_that("draw.io output contains directional anchors", {
  fc <- cohort_flow(data.frame(x = 1:3)) |>
    exclude(x == 1, label = "one")
  xml <- as_drawio(fc, show_percent = TRUE)
  expect_match(xml, "exitX=1;exitY=0.5", fixed = TRUE)
  expect_match(xml, "exitX=0.5;exitY=1", fixed = TRUE)
  expect_match(xml, "%")
})
