# cohortFlow 0.3.1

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
* `takeSample()` draws a random subsample from the caller's random number
  stream; call `set.seed()` beforehand to make it reproducible.
* `undo()` rewinds the last steps, data included, and `flowExcluded()` returns
  the observations that left the cohort, with the step that removed them.
* `plot()` draws the flow chart with base graphics; `asDot()`/`writeDot()`
  export Graphviz DOT; `knit_print()` renders a flow in a knitr chunk,
  as Mermaid in Quarto HTML documents and with `plot()` everywhere else.
* `attritionTable()` produces a publication-ready attrition table, and
  `flowLabels()` translates the text added to diagrams and tables, including
  the default step labels (en/de/fr).
* `style = "consort"` omits the decision diamonds for the conventional layout
  and shows the step labels in the boxes instead.

* `flowSteps()` and `flowReasons()` report in `nMissing` how many observations
  had a missing condition, and `print()` shows it when there were any.

## Changes

* Modifying functions return visibly.
* `decide()` gained `outcome=`, which stores the classification in the study
  sample. `branch()` deliberately has no such argument.
* `as.data.frame()` returns the study sample; the audit trail stays with
  `flowSteps()`.
* All four back ends share one diagram model, so layout and wording cannot
  diverge between them.
* Conditions in every step see the `.data` pronoun, not just `derive()`.
* The first argument of `derive()` is called `.flow`, so that a variable named
  `x` can be derived.

## Fixes

* Steps that exclude nobody no longer label the retained observations with the
  exclusion criterion; the box reports "Remaining" and the zero count.
* `finalLabel` and `finalNote` are no longer ignored when the last step removed
  nobody or was a `branch()`.
* `flowExcluded()` returns dates as text rather than as day numbers when a
  column changed between a date and another class.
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
* `linkStep()` compares factor keys by label instead of by internal code, which
  could link the wrong observations, and rejects keys of incompatible types.
* `flowExcluded()` keeps the class of columns that were added or changed after
  the first exclusion (dates, factors).
* `takeSample(prop = )` is no longer subject to floating-point truncation.
* The analysis-sample box shows the percentage of the step that led to it
  instead of a constant 100%.
* `plot()` wraps long labels instead of shrinking the whole chart.
* Mermaid edge labels are quoted, so that they may contain brackets; the last
  line of itemised DOT boxes is aligned with the others.
* `undo()` preserves row names.
* The column names `.step` and `.reason`, which `flowExcluded()` adds, are
  reserved; they used to produce duplicated columns.
