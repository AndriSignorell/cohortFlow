fc <- exclude(cohortFlow(data.frame(age = c(12, 30))), age < 18)

test_that("knit_print plots outside of Quarto HTML documents", {
  skip_if_not_installed("knitr")
  pdf(NULL)
  on.exit(dev.off())
  out <- knitr::knit_print(fc)
  expect_s3_class(out, "knit_asis")
  expect_false(grepl("mermaid", out))
})

test_that("knit_print emits a Mermaid cell in Quarto HTML documents", {
  skip_if_not_installed("knitr")
  old <- knitr::opts_knit$get(c("quarto.version", "rmarkdown.pandoc.to"))
  knitr::opts_knit$set(quarto.version = "1.8", rmarkdown.pandoc.to = "html")
  op <- options(cohortFlow.knitrArgs = list(style = "consort", cex = 0.7))
  on.exit({
    knitr::opts_knit$set(old)
    options(op)
  })
  expect_match(knitr::knit_print(fc), "```{mermaid}", fixed = TRUE)
  options(cohortFlow.knitrArgs = list(styel = "consort"))
  expect_error(knitr::knit_print(fc), "styel")
})
