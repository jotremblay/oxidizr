# Analyze Oxidation (Main Workflow)

Main analysis function that performs complete oxidation analysis.

## Usage

``` r
analyze_oxidation(
  study,
  time_range = NULL,
  aggregate = FALSE,
  calc_energy = TRUE,
  control_protocol = NULL,
  validate = TRUE,
  strict = FALSE,
  validation_thresholds = NULL,
  exercise_duration = 120,
  constants = oxidation_constants(),
  uncertainty = oxidation_uncertainty(),
  rref_by_subject = FALSE
)
```

## Arguments

- study:

  An OxidationStudy object

- time_range:

  Optional time range to filter (vector of 2)

- aggregate:

  Logical, aggregate by time point (default: FALSE). The aggregated data
  keep the SD and number of replicates, which give the data-based
  uncertainty of VO2 and VCO2.

- calc_energy:

  Logical, calculate energy contributions (default: TRUE)

- control_protocol:

  Name of control protocol for Rref (required if isotopes present)

- validate:

  Logical, whether to validate data before analysis (default: TRUE)

- strict:

  Logical, whether to stop on validation errors (default: FALSE). If
  FALSE (default), warnings are issued but analysis continues. If TRUE,
  analysis stops if validation errors are found.

- validation_thresholds:

  Optional custom thresholds list (see calorimetry_thresholds)

- exercise_duration:

  Exercise duration in minutes, used for the sweat loss and the protein
  oxidation rate (default: 120)

- constants:

  The constants of the calculations, from
  [`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md)
  (default: the oxidizr defaults).

- uncertainty:

  The input uncertainties to propagate, from
  [`oxidation_uncertainty()`](https://jotremblay.github.io/oxidizr/reference/oxidation_uncertainty.md).
  The default propagates only what the data show (replicate SDs,
  control-group SD of Rref). Use NULL for no propagation.

- rref_by_subject:

  Logical, take Rref from each subject's own control trial (crossover
  studies; see
  [`calc_rref()`](https://jotremblay.github.io/oxidizr/reference/calc_rref.md)).
  Default: FALSE.

## Value

An OxidationResults S7 object. When an uncertainty was propagated,
`oxidation_rates` and `energy_contributions` have, for each variable,
`<var>_u` (standard uncertainty) and `<var>_u_sys` (its systematic
part), and the `uncertainty` slot holds every contribution (see
[`uncertainty_budget()`](https://jotremblay.github.io/oxidizr/reference/uncertainty_budget.md)).

## Examples

``` r
if (FALSE) { # \dontrun{
study <- oxidation_study(
  calorimetry = calo_data,
  isotopes = iso_data,
  subjects = subject_data
)
results <- analyze_oxidation(study, time_range = c(30, 120))

# With strict validation
results <- analyze_oxidation(study, validate = TRUE, strict = TRUE)

# Other constants, and stated measurement uncertainties
results <- analyze_oxidation(
  study,
  constants = oxidation_constants(molar_volume = "real_gas"),
  uncertainty = oxidation_uncertainty(vo2 = 0.01, vco2 = 0.01, rexp = 0.1)
)
} # }
```
