# Calculate Exogenous CHO Oxidation

Calculate the rate of exogenous (ingested) carbohydrate oxidation using
13C isotope enrichment data.

## Usage

``` r
calc_exogenous_cho(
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

  An IsotopeData object

- rref:

  Reference enrichment (from calc_rref or data frame with rref column)

- co2_cho_ratio:

  L CO2 produced per g glucose oxidized (default:
  `stoich_coefficients$co2_cho_ratio`, 0.7465 L/g)

## Value

A tibble with exogenous CHO oxidation rates (g/min)

## Details

The calculation uses the formula: CHOexo = VCO2 \* ((Rexp - Rref) /
(Rexo - Rref)) / k

Where:

- Rexp = 13C enrichment of expired CO2

- Rref = background 13C enrichment of expired CO2, from the control
  trial

- Rexo = 13C enrichment of the ingested substrate

- k = L CO2 per g glucose oxidized, from the glucose reaction C6H12O6 +
  6 O2 -\> 6 CO2 + 6 H2O: 6 x 22.414 / 180.16 = 0.7465

This is the Mosora equation, from a 13C mass balance on expired CO2
(Telmosse, 2022, pp. 66-68). Telmosse uses k = 0.747 (6 x 22.4 / 180).
Taking Rref from an exercise trial without exogenous glucose limits the
overestimation caused by the rise of background enrichment during
exercise (Telmosse, 2022, pp. 70-71). See
[`vignette("stoichiometry")`](https://jotremblay.github.io/oxidizr/articles/stoichiometry.md).
