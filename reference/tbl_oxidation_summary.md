# Oxidation Summary Table

Create a summary table of oxidation rates. Values are summarised with
[`summarize_oxidation()`](https://jotremblay.github.io/oxidizr/reference/summarize_oxidation.md):
each subject's rows are averaged first, so `n` counts subjects and the
error describes between-subject variation.

## Usage

``` r
tbl_oxidation_summary(
  results,
  by = NULL,
  vars = NULL,
  decimals = 2,
  error = c("sd", "se", "ci"),
  level = 0.95,
  unit = NULL
)
```

## Arguments

- results:

  An OxidationResults object

- by:

  Grouping variable (e.g., "protocol")

- vars:

  Variables to include (NULL = auto)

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

A gt table object. When the data hold `<var>_u_sys` columns (systematic
standard uncertainty), each variable gets an extra "+/- systematic"
column.
