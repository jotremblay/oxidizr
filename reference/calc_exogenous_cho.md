# Calculate Exogenous CHO Oxidation

Calculate the rate of exogenous (ingested) carbohydrate oxidation using
13C isotope enrichment data.

## Usage

``` r
calc_exogenous_cho(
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

  An IsotopeData object

- rref:

  Reference enrichment (from calc_rref or data frame with rref column)

- co2_cho_ratio:

  L CO2 produced per g glucose oxidized (default:
  `stoich_coefficients$co2_cho_ratio`, 0.7465 L/g)

- co2_recovery:

  Fraction of the CO2 produced in the tissues that is recovered in
  expired gas (default: 1). Burelle et al. (1999) use 1 during exercise
  and 0.8 at rest, where the bicarbonate pool retains about 20 percent
  of the 13CO2 produced.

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

Péronnet et al. (1990, Eq. 7) show that this equation is valid only when
the background composition does not change between the reference and the
experimental condition. With an exercise control trial as the reference
and glucose of low enrichment, the equation still overestimated
exogenous glucose oxidation by 10 to 20 percent. Two remedies exist: a
substrate of high enrichment (Péronnet et al., 1993), or two trials with
different enrichments
([`calc_exogenous_cho_dual()`](https://jotremblay.github.io/oxidizr/reference/calc_exogenous_cho_dual.md)).
VCO2 is the measured value, not corrected for protein oxidation (Couture
et al., 2002). The labelled CO2 needs 30 to 40 min of exercise to
equilibrate with the bicarbonate pool, so Péronnet and co-authors
compute the rates only after that delay. See
[`vignette("peronnet-methods")`](https://jotremblay.github.io/oxidizr/articles/peronnet-methods.md).

## References

Burelle, Y., Péronnet, F., Charpentier, S., Lavoie, C., Hillaire-Marcel,
C., & Massicotte, D. (1999). Oxidation of an oral \[13C\]glucose load at
rest and prolonged exercise in trained and sedentary subjects. *Journal
of Applied Physiology*, *86*(1), 52-60.
[doi:10.1152/jappl.1999.86.1.52](https://doi.org/10.1152/jappl.1999.86.1.52)

Couture, S., Massicotte, D., Lavoie, C., Hillaire-Marcel, C., &
Péronnet, F. (2002). Oral \[13C\]glucose and endogenous energy substrate
oxidation during prolonged treadmill running. *Journal of Applied
Physiology*, *92*(3), 1255-1260.
[doi:10.1152/japplphysiol.00437.2001](https://doi.org/10.1152/japplphysiol.00437.2001)

Péronnet, F., Massicotte, D., Brisson, G., & Hillaire-Marcel, C. (1990).
Use of 13C substrates for metabolic studies in exercise: methodological
considerations. *Journal of Applied Physiology*, *69*(3), 1047-1052.
[doi:10.1152/jappl.1990.69.3.1047](https://doi.org/10.1152/jappl.1990.69.3.1047)

Péronnet, F., Adopo, E., Massicotte, D., Brisson, G., & Hillaire-Marcel,
C. (1993). Comparison of two methods for computing exogenous substrate
oxidation using 13C-labeling. *Medicine and Science in Sports and
Exercise*, *25*(2), 297-302.
