# Plot CHO Partition

Create a stacked bar chart of the energy contributions with the
carbohydrate sources shown apart.

## Usage

``` r
plot_cho_partition(
  results,
  by = "protocol",
  type = c("exo_endo", "mus_liv"),
  ...
)
```

## Arguments

- results:

  An OxidationResults object

- by:

  Grouping variable

- type:

  Type of partition: `"exo_endo"` (exogenous and endogenous CHO) or
  `"mus_liv"` (exogenous glucose, glucose from the liver and muscle
  glycogen; Péronnet et al., 1998)

- ...:

  Other arguments of
  [`plot_energy_contribution()`](https://jotremblay.github.io/oxidizr/reference/plot_energy_contribution.md)

## Value

A ggplot2 object

## Examples

``` r
results <- analyze_oxidation(example_study(), control_protocol = "Water",
                             time_range = c(60, 120), validate = FALSE)
#> 
#> ── Analyzing Oxidation ─────────────────────────────────────────────────────────
#> ℹ Filtering to time range: 60 - 120
#> ℹ Calculating protein oxidation from urea
#> ℹ Calculating substrate oxidation
#> ℹ Calculating exogenous CHO oxidation
#> ℹ Calculating energy contributions
#> ℹ Propagating uncertainty (linear): rref_subject
#> ✔ Analysis complete
plot_cho_partition(results, type = "mus_liv")
```
