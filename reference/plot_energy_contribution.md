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

  Show CHO partition (exo/endo) instead of total

- show_error:

  Show error bars

- error_type:

  Type of error bars: "sd", "se" or "ci" (t-based confidence interval).
  Means and errors are computed across subjects with
  [`summarize_oxidation()`](https://jotremblay.github.io/oxidizr/reference/summarize_oxidation.md).

- level:

  Confidence level when `error_type = "ci"` (default 0.95)

## Value

A ggplot2 object
