# cohortFlow

Auditable cohort flow charts for R.

Between the raw extract and the analysis sample lies a sequence of decisions:
eligibility criteria, consent, record linkage, a random subsample. Journals ask
for a flow chart of that sequence, reviewers ask for the numbers behind it, and
six months later someone asks why the denominator changed.

`cohortFlow` keeps the study sample and its history in one object, so the flow
chart, the attrition table and the removed observations all come from the same
record.

```r
set.seed(2024)
fc <- cohortFlow(patients, label = "Screened population", id = "id") |>
  excludeReasons(
    "Younger than 18 years" = age < 18,
    "No informed consent"   = !consent
  ) |>
  linkStep(registry, by = "id", label = "Linked to registry") |>
  takeSample(prop = 0.8)

plot(fc, style = "consort", showPercent = TRUE)
attritionTable(fc, format = TRUE)
flowExcluded(fc)
```

Diagrams can also be exported with `asMermaid()`, `asDot()` and `asDrawio()`.
`flowLabels()` translates the text the diagrams add (English, German, French).

## Related packages

`consort`, `consortr` and `flowchart` also draw CONSORT diagrams. They take a
prepared disposition table as input. `cohortFlow` instead carries the data
through the flow, which is what makes `flowExcluded()`, `undo()` and the
guarantee that chart and text cannot disagree possible.
