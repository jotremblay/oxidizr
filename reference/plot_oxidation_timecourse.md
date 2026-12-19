# Plot Oxidation Time Course

Create a time course plot of substrate oxidation rates.

## Usage

``` r
plot_oxidation_timecourse(
  results,
  substrate = c("all", "cho", "fat", "protein"),
  by = NULL,
  time_col = "time",
  show_error = TRUE,
  error_type = c("sd", "se", "ci"),
  dodge_width = 3,
  level = 0.95
)
```

## Arguments

- results:

  An OxidationResults object or data frame

- substrate:

  Which substrate(s) to plot: "cho", "fat", "protein", or "all"

- by:

  Grouping variable for color/linetype (e.g., "protocol")

- time_col:

  Name of the time column

- show_error:

  Show error bars

- error_type:

  Type of error bars: "sd", "se" or "ci" (t-based confidence interval).
  Means and errors are computed across subjects with
  [`summarize_oxidation()`](https://jotremblay.github.io/oxidizr/reference/summarize_oxidation.md).

- dodge_width:

  Width for position_dodge (default: 3)

- level:

  Confidence level when `error_type = "ci"` (default 0.95)

## Value

A ggplot2 object

## Examples

``` r
results <- analyze_oxidation(example_study(), control_protocol = "Water",
                             validate = FALSE)
#> 
#> ── Analyzing Oxidation ─────────────────────────────────────────────────────────
#> ℹ Calculating protein oxidation from urea
#> ℹ Calculating substrate oxidation
#> ℹ Calculating exogenous CHO oxidation
#> ℹ Calculating energy contributions
#> ℹ Propagating uncertainty (linear): rref_subject
#> ✔ Analysis complete
plot_oxidation_timecourse(results, by = "protocol", error_type = "se")
```
