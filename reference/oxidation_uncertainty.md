# Input Uncertainties to Propagate

State the standard uncertainty of each input of
[`analyze_oxidation()`](https://jotremblay.github.io/oxidizr/reference/analyze_oxidation.md).
The analysis then reports, for each computed rate, its standard
uncertainty and the part of it that is systematic. See
[`vignette("uncertainty")`](https://jotremblay.github.io/oxidizr/articles/uncertainty.md).

## Usage

``` r
oxidation_uncertainty(
  vo2 = "data",
  vco2 = "data",
  volume = 0,
  rexp = 0,
  rexo = 0,
  rpla = 0,
  rref = "data",
  protein = 0,
  method = c("linear", "monte_carlo"),
  n_draws = 1000,
  kind = list()
)
```

## Arguments

- vo2, vco2:

  Relative standard uncertainty of each VO2 and VCO2 value, or `"data"`
  (default).

- volume:

  Relative standard uncertainty shared by VO2 and VCO2 (for example a
  flow or volume calibration error). It moves both gases together, so
  its effect on CHO and fat is much smaller than that of independent
  errors. Default: 0.

- rexp:

  Absolute standard uncertainty of the expired CO2 enrichment of the
  trials with exogenous substrate (the analysis precision). Default: 0.

- rexo:

  Absolute standard uncertainty of the enrichment of the ingested
  substrate. Default: 0.

- rpla:

  Absolute standard uncertainty of the plasma glucose enrichment.
  Default: 0.

- rref:

  Absolute standard uncertainty of the background enrichment, or
  `"data"` (default).

- protein:

  Relative standard uncertainty of protein oxidation (applied to the
  urea concentrations). Default: 0.

- method:

  `"linear"` (default): first-order propagation (GUM). Each source moves
  its input by one standard uncertainty and the calculations run again;
  the change is the contribution of that source. It is exact for the
  linear CHO and fat equations and gives
  [`uncertainty_budget()`](https://jotremblay.github.io/oxidizr/reference/uncertainty_budget.md).
  `"monte_carlo"`: the calculations run `n_draws` times with normal
  random inputs (GUM Supplement 1), for the random and the systematic
  sources apart. Use it when a result is not linear in its inputs, for
  example exogenous CHO when Rexo - Rref is small. Call
  [`set.seed()`](https://rdrr.io/r/base/Random.html) first to repeat a
  result.

- n_draws:

  Number of Monte Carlo draws (default: 1000).

- kind:

  Named list that changes the kind ("random" or "systematic") of a
  source. Defaults: `volume` and `rexo` are systematic, and a numeric
  `rref` is systematic (random with `rref_by_subject = TRUE`); the
  others are random. With `rref = "data"`, the design sets the kinds, as
  described above.

## Value

An object of class `oxidation_uncertainty`.

## Details

Each source is either `"data"`, a number, or 0 (not propagated):

- Gas exchange and protein are relative standard uncertainties (0.01 =
  1%).

- Isotope enrichments are absolute standard uncertainties, in the units
  of the IsotopeData (for example per mil PDB).

`"data"` takes the uncertainty from the data when the data hold it, and
skips the source otherwise:

- `vo2`, `vco2`: SD / sqrt(n) of the replicates of each mean, from
  [`aggregate_calorimetry()`](https://jotremblay.github.io/oxidizr/reference/aggregate_calorimetry.md)
  (`analyze_oxidation(aggregate = TRUE)`). When both come from the data,
  their replicate correlation is kept (breathing moves both gases): the
  source `vo2` moves VO2 and the correlated part of VCO2, and `vco2` the
  rest of VCO2. A mean of one replicate has no SD, so its row gets an NA
  uncertainty.

- `rref`: the SD of the control trials
  ([`calc_rref()`](https://jotremblay.github.io/oxidizr/reference/calc_rref.md)),
  with each row getting the control-group mean. If the row's subject did
  the control trial (crossover), the mean contains that subject's own
  background: the error is SD \* sqrt(1 - 1/n), random (source
  `rref_subject`), and nothing is shared. If not (parallel groups), the
  error is SD, random (`rref_subject`), plus SD / sqrt(n), the
  uncertainty of the group mean, shared by all subjects (`rref_mean`,
  systematic). With `rref_by_subject = TRUE` there is no group SD, so
  give a number (the within-subject variation of the background, random
  by default).

A **random** error differs from one observation to the next; across
subjects it averages out, and the SD of the results already contains it.
A **systematic** error (calibration, the drink enrichment, the
group-mean Rref of a parallel control group) shifts every subject in the
same direction; the SD, SE and CI across subjects do not show it, so
report it apart (`<var>_u_sys`).

In the linear method, a source moves all rows together. Each row's
uncertainty is still right. Only values that combine rows (the
subject-mean VO2 of the sweat balance) treat the row errors as
correlated; the effect on protein oxidation is negligible.

## See also

[`analyze_oxidation()`](https://jotremblay.github.io/oxidizr/reference/analyze_oxidation.md),
[`uncertainty_budget()`](https://jotremblay.github.io/oxidizr/reference/uncertainty_budget.md),
[`vignette("uncertainty")`](https://jotremblay.github.io/oxidizr/articles/uncertainty.md)

## Examples

``` r
# Only what the data show (the default of analyze_oxidation())
oxidation_uncertainty()
#> <oxidation_uncertainty> linear 
#>   vo2      from the data      random
#>   vco2     from the data      random
#>   volume   not propagated     systematic
#>   rexp     not propagated     random
#>   rexo     not propagated     systematic
#>   rpla     not propagated     random
#>   rref     from the data      set by the design
#>   protein  not propagated     random

# Stated values: 1% on each gas, 0.1 per mil on Rexp, 1 per mil on Rexo
oxidation_uncertainty(vo2 = 0.01, vco2 = 0.01, rexp = 0.1, rexo = 1)
#> <oxidation_uncertainty> linear 
#>   vo2      0.01 relative      random
#>   vco2     0.01 relative      random
#>   volume   not propagated     systematic
#>   rexp     0.1 absolute       random
#>   rexo     1 absolute         systematic
#>   rpla     not propagated     random
#>   rref     from the data      set by the design
#>   protein  not propagated     random
```
