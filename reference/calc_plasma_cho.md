# Calculate Plasma CHO Oxidation

Calculate plasma-derived carbohydrate oxidation using Rpla enrichment.

## Usage

``` r
calc_plasma_cho(
  calo,
  isotopes,
  rref,
  co2_cho_ratio = stoich_coefficients$co2_cho_ratio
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

## Value

A tibble with plasma CHO oxidation rates

## Details

CHOpla = VCO2 \* ((Rexp - Rref) / (Rpla - Rref)) / k

This represents total CHO oxidation from plasma glucose pool. k is the L
CO2 produced per g glucose (see
[`calc_exogenous_cho()`](https://jotremblay.github.io/oxidizr/reference/calc_exogenous_cho.md)).
