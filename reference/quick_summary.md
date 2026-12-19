# Quick Summary of Oxidation Results

Print a quick summary of key oxidation metrics as mean +/- SD across
subjects (each subject's rows are averaged first, see
[`summarize_oxidation()`](https://jotremblay.github.io/oxidizr/reference/summarize_oxidation.md)).
Without a subject column, rows are the unit.

## Usage

``` r
quick_summary(results, by = NULL)
```

## Arguments

- results:

  An OxidationResults object or data frame

- by:

  Optional grouping variable (currently unused)

## Value

Invisible NULL (prints summary to console)
