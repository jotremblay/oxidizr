# Summarize Oxidation Results

Summarise oxidation, gas exchange and energy columns with the subject as
the unit of analysis. Each subject's rows are first averaged within the
`by` groups; the subject means are then summarised across subjects. This
avoids pseudo-replication: `n` counts subjects, and the SD describes
between-subject variation only.

## Usage

``` r
summarize_oxidation(data, vars = NULL, by = NULL, level = 0.95, unit = "id")
```

## Arguments

- data:

  A data frame, e.g. `results@oxidation_rates` or
  `results@energy_contributions`.

- vars:

  Numeric columns to summarise. `NULL` selects every column present
  among `cho_total`, `fat_total`, `protein_ox`, `cho_exo`, `cho_endo`,
  `cho_pla`, `cho_mus`, `cho_liv`, `rer`, `vo2_lmin`, `vco2_lmin`, and
  every column starting with `e_` or `pct_`. Columns ending in `_u` or
  `_u_sys` (uncertainties) are never summarised as variables.

- by:

  Grouping column(s), e.g. `"protocol"` or `c("time", "protocol")`.

- level:

  Confidence level of the t-based interval (default 0.95).

- unit:

  Column identifying the unit of analysis (default `"id"`, the subject).
  If `NULL` or absent from `data`, each row is treated as a unit and a
  message says so.

## Value

A tibble with the `by` columns, `n` (number of units), and for each
variable `<var>_mean`, `<var>_sd`, `<var>_se` (SD / sqrt(k), with k the
number of non-missing units), `<var>_ci_low` and `<var>_ci_high` (mean
-/+ qt(1 - (1 - level) / 2, k - 1) \* SE; `NA` when k \< 2). When `data`
has a `<var>_u_sys` column (systematic standard uncertainty), the result
also has `<var>_u_sys`, its mean over units. Systematic error is shared
by all subjects, so it is not divided by sqrt(n).

## Examples

``` r
ox <- data.frame(
  id = c(1, 1, 2, 3),
  cho_total = c(1.0, 1.2, 1.5, 1.8)
)
summarize_oxidation(ox)
#> # A tibble: 1 × 6
#>       n cho_total_mean cho_total_sd cho_total_se cho_total_ci_low
#>   <int>          <dbl>        <dbl>        <dbl>            <dbl>
#> 1     3           1.47        0.351        0.203            0.594
#> # ℹ 1 more variable: cho_total_ci_high <dbl>
```
