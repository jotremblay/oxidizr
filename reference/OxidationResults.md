# Oxidation Results Class

S7 class for storing the results of oxidation analysis.

## Arguments

- oxidation_rates:

  Data frame with oxidation rates (g/min)

- energy_contributions:

  Data frame with energy contributions (kcal and %)

- partition:

  Data frame with CHO partitioning (exo/endo/mus/liv)

- study:

  The original OxidationStudy object

- settings:

  List of analysis settings used

- constants:

  The
  [`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md)
  set used by the analysis

- uncertainty:

  Data frame with one row per observation, variable and source of
  uncertainty (see
  [`oxidation_uncertainty()`](https://jotremblay.github.io/oxidizr/reference/oxidation_uncertainty.md)),
  or NULL when no uncertainty was propagated. Columns: `row_id` (row of
  `oxidation_rates`), `variable`, `source`, `kind` ("random" or
  "systematic"), `input_u` (standard uncertainty of the input) and
  `contribution` (change in the variable for one standard uncertainty of
  the input).

## Value

An OxidationResults S7 object
