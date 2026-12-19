# Plot RER Time Course

Create a time course plot of Respiratory Exchange Ratio.

## Usage

``` r
plot_rer_timecourse(
  results,
  by = NULL,
  time_col = "time",
  show_error = TRUE,
  error_type = c("sd", "se", "ci"),
  level = 0.95
)
```

## Arguments

- results:

  An OxidationResults object or data frame

- by:

  Grouping variable for color (e.g., "protocol")

- time_col:

  Name of the time column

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
