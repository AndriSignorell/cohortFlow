# cohortFlow 0.3.0

Ground-up rework of the initial draft. The package now carries the study
sample through the flow instead of only recording counts.

## New

* `include()` as the inclusion counterpart of `exclude()`, with explicit
  missing-value handling rather than a negated condition.
* `excludeReasons()` for the itemised CONSORT exclusion box, with
  `overlap = "first"` (each observation attributed once) or `"any"`.
* `linkStep()` records record-linkage attrition. Keys are compared value by
  value, so separators inside a key cannot create false matches, and a missing
  key never matches.
* `takeSample()` draws a reproducible random subsample and keeps the seed in
  the audit trail.
* `undo()` rewinds the last steps, data included, and `flowExcluded()` returns
  the observations that left the cohort, with the step that removed them.
* `plot()` draws the flow chart with base graphics; `asDot()`/`writeDot()`
  export Graphviz DOT; `knit_print()` renders a flow in a knitr chunk.
* `attritionTable()` produces a publication-ready attrition table, and
  `flowLabels()` translates every user-visible string (en/de/fr).
* `style = "consort"` omits the decision diamonds for the conventional layout.

## Changes

* Modifying functions return visibly.
* `decide()` gained `outcome=`, which stores the classification in the study
  sample. `branch()` deliberately has no such argument.
* `as.data.frame()` returns the study sample; the audit trail stays with
  `flowSteps()`.
* All four back ends share one diagram model, so layout and wording cannot
  diverge between them.
* Conditions in every step see the `.data` pronoun, not just `derive()`.

## Fixes

* draw.io labels are escaped for HTML as well as XML; geometry values can no
  longer be written in scientific notation.
* The trailing "Remaining" box and the analysis-sample box are no longer drawn
  twice with the same count; `finalNode` controls the behaviour.
* `finalNode = "never"` is honoured before a terminal `decide()`.
* Steps that remove nothing are drawn on the main path instead of as an empty
  side branch, and the side box reports `nEvent` rather than `nRemoved`.
* `flowExcluded()` no longer reports the observations of a terminal `decide()`
  as excluded, and returns the same columns when the result is empty.
* `plot(border = NA)` keeps the arrows; their colour is `arrowCol`.
