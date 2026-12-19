# Energy Contribution Table

Create a table of energy contributions by substrate, summarised with
[`summarize_oxidation()`](https://jotremblay.github.io/oxidizr/reference/summarize_oxidation.md)
(the subject is the unit).

## Usage

``` r
tbl_energy_contribution(
  results,
  by = NULL,
  show_kcal = TRUE,
  show_percent = TRUE,
  decimals = 1,
  error = c("sd", "se", "ci"),
  level = 0.95,
  unit = NULL
)
```

## Arguments

- results:

  An OxidationResults object

- by:

  Grouping variable

- show_kcal:

  Show absolute energy (kcal/min)

- show_percent:

  Show percentage contributions

- decimals:

  Number of decimal places

- error:

  Statistic shown with the mean: `"sd"` and `"se"` give "mean +/-
  value"; `"ci"` gives "mean (low to high)", a t-based confidence
  interval. A source note names the statistic.

- level:

  Confidence level when `error = "ci"` (default 0.95).

- unit:

  Subject column used as the unit of analysis. `NULL` uses the study's
  ID column, or `"id"`; when neither is present, rows are the unit.

## Value

A gt table object
