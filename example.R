

devtools::document()
devtools::load_all()


d.set <- alloy::Pima


fc <- cohortFlow(
  d.set,
  label = "Total population >=25 years",
  note = "Only women older then 24 year"
) |>
  
  exclude(
    pregnant < 1,
    label = "At least one pregnancy",
    note = "No childless women"
  ) |>
  
  exclude(
    !is.na(triceps),
    label = "Triceps value must be known"
  ) |>
  
  decide(
    pedigree > 0.1,
    yes = "Sample",
    no =  "Excluded",
    label = 
)

summary(fc)
fc


flowData(fc)
flowSteps(fc)

flow


write_drawio(
  fc,
  "parkinson_cohort_flow.drawio",
  final_label = "Logistic regression sample",
  show_percent = TRUE,
  percent_basis = "step"
)


