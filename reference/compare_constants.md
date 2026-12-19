# Compare Results Across Constant Sets

Run the analysis with several
[`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md)
sets and summarise the results of each, to see how much the choice of
constants changes them. This difference is a model choice, not a
measurement error, so it is shown apart and does not enter the
propagated uncertainty.

## Usage

``` r
compare_constants(
  study,
  sets = NULL,
  vars = c("cho_total", "fat_total"),
  by = NULL,
  ...
)
```

## Arguments

- study:

  An OxidationStudy object.

- sets:

  A named list of
  [`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md)
  sets. Default (NULL): the oxidizr defaults, then each other option of
  each part, one at a time.

- vars:

  Variables to summarise (from `oxidation_rates` or, for `e_` and `pct_`
  columns, `energy_contributions`).

- by:

  Optional grouping columns (for example `"protocol"`).

- ...:

  Other arguments of
  [`analyze_oxidation()`](https://jotremblay.github.io/oxidizr/reference/analyze_oxidation.md),
  for example `control_protocol` or `time_range`.

## Value

A tibble with one row per set (and `by` group): `set`, the `by` columns,
`n` and, for each variable, the summary columns of
[`summarize_oxidation()`](https://jotremblay.github.io/oxidizr/reference/summarize_oxidation.md)
(mean, SD, SE, CI).

## See also

[`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md),
[`vignette("uncertainty")`](https://jotremblay.github.io/oxidizr/articles/uncertainty.md)

## Examples

``` r
if (FALSE) { # \dontrun{
compare_constants(study, vars = c("cho_total", "fat_total"))

compare_constants(study, sets = list(
  oxidizr = oxidation_constants(),
  peronnet_massicotte = oxidation_constants(lipid = "fatty_acid", molar_volume = "real_gas")
))
} # }
```
