# Building auditable cohort flows

`CohortFlow` provides a small base R interface for constructing reproducible
cohort-flow diagrams. The object keeps the current study sample together with a
chronological audit trail, while Mermaid and draw.io exporters turn the same
recorded steps into diagrams.

## The flow model

Each operation has one clearly defined effect on the active cohort:

| Operation | Effect |
|---|---|
| `derive()` | adds variables without changing the cohort |
| `exclude()` | removes observations for which the condition is `TRUE` |
| `branch()` | sends `TRUE` to a side branch and continues along `FALSE` |
| `decide()` | creates two terminal outcomes and closes the flow |

This is deliberately a linear cohort model with side exits. A non-terminal
`branch()` is therefore not an arbitrary tree: only its `no` path remains
active for later steps.

## A complete example

```r
patients <- data.frame(
  id       = 1:8,
  age      = c(17, 44, 72, 38, 81, 66, 51, 59),
  consent  = c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE),
  complete = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE),
  score    = c(.10, .72, .88, .55, .91, .32, .65, .21)
)

flow <- cohortFlow(
  patients,
  label = "Source population",
  note = "Patients screened for eligibility",
  id = "id"
) |>
  derive(
    adult = age >= 18,
    highScore = score >= .60
  ) |>
  exclude(
    !adult,
    label = "Younger than 18 years"
  ) |>
  exclude(
    !consent,
    label = "No consent"
  ) |>
  branch(
    !complete,
    yes = "Incomplete records",
    no = "Complete records",
    label = "Incomplete record"
  ) |>
  decide(
    highScore,
    yes = "High score",
    no = "Low score",
    label = "High score"
  )
```

The resulting flow is:

```mermaid
flowchart TB
  S["Source population<br/>n = 8"] --> D1{"Younger than 18 years?"}
  D1 -->|Yes| X1["Excluded<br/>n = 1"]
  D1 -->|No| R1["Remaining<br/>n = 7"]
  R1 --> D2{"No consent?"}
  D2 -->|Yes| X2["Excluded<br/>n = 1"]
  D2 -->|No| R2["Remaining<br/>n = 6"]
  R2 --> D3{"Incomplete record?"}
  D3 -->|Yes| X3["Incomplete records<br/>n = 1"]
  D3 -->|No| R3["Complete records<br/>n = 5"]
  R3 --> F["Analysis sample<br/>n = 5"]
  F --> D4{"High score?"}
  D4 -->|Yes| Y["High score<br/>n = 3"]
  D4 -->|No| N["Low score<br/>n = 2"]
```

`derive()` steps are retained in the audit trail but are not drawn because they
do not change cohort membership.

## Inspecting data and steps

`flowData()` returns the active cohort. A terminal `decide()` classifies the
cohort but does not remove either outcome, so the example still contains five
rows.

```r
flowData(flow)

flowSteps(flow)[, c(
  "step", "type", "label", "nIn", "nEvent", "nRemoved", "nRemaining"
)]
```

The main count invariants are:

```r
nIn == nRemoved + nRemaining  # exclusion or non-terminal branch
nIn == nYes + nNo             # branch or terminal decision
```

If `id` was supplied to `cohortFlow()`, event identifiers can be included as a
list column:

```r
flowSteps(flow, includeIds = TRUE)$idsEvent
```

For exclusions, `idsEvent` contains the removed identifiers. For `branch()` and
`decide()`, it contains identifiers assigned to `yes`. Identifiers must be
unique and non-missing, and the identifier column cannot be replaced by
`derive()`.

## Missing conditions

Missing logical results are handled explicitly:

```r
exclude(flow, condition, na = "keep")
exclude(flow, condition, na = "remove")
exclude(flow, condition, na = "error")

branch(flow, condition, yes, no, na = "no")
branch(flow, condition, yes, no, na = "yes")
branch(flow, condition, yes, no, na = "error")
```

`decide()` uses the same `"no"`, `"yes"`, and `"error"` choices as
`branch()`.

## Sequential and atomic derivations

Variables in one `derive()` call are evaluated from left to right. Later
expressions can use variables created earlier, either directly or through
`.data`:

```r
derivedFlow <- cohortFlow(data.frame(x = 1:3)) |>
  derive(
    x2 = x^2,
    large = .data$x2 > 4
  )
```

The update is atomic: if any expression fails, neither the data nor the audit
trail is changed.

## Exporting diagrams

Raw Mermaid source is returned by default:

```r
mermaid <- asMermaid(
  flow,
  showPercent = TRUE,
  percentBasis = "initial"
)

writeMermaid(flow, "cohort-flow.mmd")
```

For direct insertion into Quarto or Markdown, use a code fence:

```r
asMermaid(flow, fence = "quarto")
asMermaid(flow, fence = "markdown")
```

An editable diagrams.net document can be created with:

```r
xml <- asDrawio(flow, showPercent = TRUE)
writeDrawio(flow, "cohort-flow.drawio")
```

Both exporters use the same chronological audit trail, support notes and
percentages, and write Unicode labels safely.

## Copy semantics

`CohortFlow` objects behave like ordinary R objects. Updating one object does
not silently change another reference:

```r
original <- cohortFlow(patients)
restricted <- exclude(original, age < 18)

nrow(flowData(original))    # 8
nrow(flowData(restricted))  # 7
```

Consequently, always assign the returned value or continue with the base R
pipe. After `decide()`, the flow is terminal and no further steps can be added.
