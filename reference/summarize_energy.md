# Summarize Energy Contributions

Summarise the percentage (`pct_*`) and energy (`e_*`) columns with the
subject as the unit. A wrapper of
[`summarize_oxidation()`](https://jotremblay.github.io/oxidizr/reference/summarize_oxidation.md).

## Usage

``` r
summarize_energy(energy, by = NULL, level = 0.95, unit = "id")
```

## Arguments

- energy:

  A data frame with energy and percentage columns

- by:

  Grouping variable(s) (character vector)

- level:

  Confidence level of the t-based interval (default 0.95).

- unit:

  Column identifying the unit of analysis (default `"id"`, the subject).
  If `NULL` or absent from `data`, each row is treated as a unit and a
  message says so.

## Value

A tibble with `n` and, for each column, `<col>_mean`, `<col>_sd`,
`<col>_se`, `<col>_ci_low` and `<col>_ci_high`
