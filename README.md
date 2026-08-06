# cohortflow

`cohortflow` records study-sample construction directly in R and exports the
result as editable draw.io or Mermaid flowcharts.

```r
fc <- cohort_flow(dat, label = "Source population") |>
  exclude(age < 18, label = "Younger than 18 years") |>
  derive(pred = predict(model, newdata = .data, type = "response")) |>
  decide(pred > threshold, yes = "Positive", no = "Negative")

write_drawio(fc, "flow.drawio", show_percent = TRUE)
```
