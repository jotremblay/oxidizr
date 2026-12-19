# Plot Energy Contribution

Create a stacked bar chart of energy contributions by substrate.

## Usage

``` r
plot_energy_contribution(
  results,
  by = "protocol",
  partition = FALSE,
  show_error = TRUE,
  error_type = c("sd", "se", "ci"),
  level = 0.95
)
```

## Arguments

- results:

  An OxidationResults object

- by:

  Grouping variable (typically "protocol")

- partition:

  Which carbohydrate sources to show: `FALSE` (default) for total CHO;
  `TRUE` or `"exo_endo"` for exogenous and endogenous CHO; `"mus_liv"`
  for exogenous glucose, glucose from the liver and muscle glycogen
  (needs plasma glucose 13C). A group with no 13C partition, such as the
  control trial, shows total CHO.

- show_error:

  Show error bars. Each bar extends downward from the top of its
  segment.

- error_type:

  Type of error bars: "sd", "se" or "ci" (t-based confidence interval).
  Means and errors are computed across subjects with
  [`summarize_oxidation()`](https://jotremblay.github.io/oxidizr/reference/summarize_oxidation.md).

- level:

  Confidence level when `error_type = "ci"` (default 0.95)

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
plot_energy_contribution(results)

plot_energy_contribution(results, partition = "mus_liv", error_type = "ci")
```
