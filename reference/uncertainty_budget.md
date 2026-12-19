# Rank the Sources of Uncertainty

Show how much each source contributes to the uncertainty of one
variable, from the `uncertainty` slot of
[`analyze_oxidation()`](https://jotremblay.github.io/oxidizr/reference/analyze_oxidation.md)
results.

## Usage

``` r
uncertainty_budget(results, variable, by = NULL)
```

## Arguments

- results:

  An OxidationResults object with a propagated uncertainty.

- variable:

  The variable, for example `"cho_total"`, `"cho_exo"` or `"pct_fat"`.

- by:

  Optional columns of `results@oxidation_rates` to group by (for example
  `"protocol"` or `c("protocol", "time")`).

## Value

A tibble with the `by` columns, `source`, `kind`, `contribution` (root
mean square over the rows, in the units of the variable) and `share`
(part of the variance, 0 to 1), the largest first. With
`method = "monte_carlo"` the sources are the random and systematic
totals.

## See also

[`oxidation_uncertainty()`](https://jotremblay.github.io/oxidizr/reference/oxidation_uncertainty.md),
[`vignette("uncertainty")`](https://jotremblay.github.io/oxidizr/articles/uncertainty.md)

## Examples

``` r
if (FALSE) { # \dontrun{
res <- analyze_oxidation(study, control_protocol = "Water",
                         uncertainty = oxidation_uncertainty(vco2 = 0.01, rexp = 0.1))
uncertainty_budget(res, "cho_exo", by = "protocol")
} # }
```
