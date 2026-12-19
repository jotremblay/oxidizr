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
  rref_by_subject = FALSE,
  co2_recovery = 1,
  equilibration = 30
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

  Name of the control protocol (exercise without the labelled substrate)
  that gives the background enrichment Rref. If NULL and the IsotopeData
  holds a measured reference (its `rref` table, for example each
  subject's value at rest before ingestion; Péronnet et al., 1998), that
  table is used. A rest reference is suitable only with a substrate of
  high enrichment (Péronnet et al., 1993). If NULL and there is no
  `rref` table, the 13C calculations are skipped.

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

- co2_recovery:

  Fraction of the CO2 produced in the tissues that is recovered in
  expired gas, for the 13C equations (default: 1, exercise; Burelle et
  al., 1999, use 0.8 at rest).

- equilibration:

  Time (min) that the 13C calculations need for the labelled CO2 to
  equilibrate with the bicarbonate pool (default: 30). Péronnet and
  co-authors compute the rates only after 30 to 40 min of exercise. A
  message names the number of earlier time points; use `time_range` to
  exclude them. NULL gives no message.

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
