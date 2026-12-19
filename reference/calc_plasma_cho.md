# Calculate Plasma CHO Oxidation

Calculate plasma-derived carbohydrate oxidation using Rpla enrichment.

## Usage

``` r
calc_plasma_cho(
  calo,
  isotopes,
  rref,
  co2_cho_ratio = stoich_coefficients$co2_cho_ratio,
  co2_recovery = 1
)
```

## Arguments

- calo:

  A CalorimetryData object

- isotopes:

  An IsotopeData object (must include rpla)

- rref:

  Reference enrichment

- co2_cho_ratio:

  L CO2 produced per g glucose oxidized (default:
  `stoich_coefficients$co2_cho_ratio`, 0.7465 L/g)

- co2_recovery:

  Fraction of the CO2 produced in the tissues that is recovered in
  expired gas (default: 1; see
  [`calc_exogenous_cho()`](https://jotremblay.github.io/oxidizr/reference/calc_exogenous_cho.md)).

## Value

A tibble with plasma CHO oxidation rates

## Details

CHOpla = VCO2 \* ((Rexp - Rref) / (Rpla - Rref)) / k

This represents total CHO oxidation from plasma glucose pool. k is the L
CO2 produced per g glucose (see
[`calc_exogenous_cho()`](https://jotremblay.github.io/oxidizr/reference/calc_exogenous_cho.md)).

This is Eq. 5 of Péronnet et al. (1998). Rref is the background
composition of expired CO2, in the numerator and in the denominator; it
is not the baseline composition of plasma glucose. The equation assumes
that oxidation is the main fate of plasma glucose during exercise and
that little circulating 13C-glucose is recycled.

## References

Péronnet, F., Rhéaume, N., Lavoie, C., Hillaire-Marcel, C., &
Massicotte, D. (1998). Oral \[13C\]glucose oxidation during prolonged
exercise after high- and low-carbohydrate diets. *Journal of Applied
Physiology*, *85*(2), 723-730.
[doi:10.1152/jappl.1998.85.2.723](https://doi.org/10.1152/jappl.1998.85.2.723)
