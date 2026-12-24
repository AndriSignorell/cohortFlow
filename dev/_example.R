



devtools::document()
devtools::load_all()

devtools::check()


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
    is.na(triceps),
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

plot(fc)

as.data.frame(fc)

flowData(fc)
flowSteps(fc)

flow


writeDrawio(
  fc,
  file = "c:/temp/cohortflow/exflow.drawio"
)

cat(asMermaid(fc))
