# Exogenous Substrate Oxidation from Two Enrichments

Compute the oxidation of an exogenous substrate from two trials that are
identical except for the 13C enrichment of the ingested substrate
(Péronnet et al., 1990, Eq. 11 and 13). The background composition of
expired CO2 cancels out, so the result does not depend on a reference
value and is not biased by the shift of the background during exercise.

## Usage

``` r
calc_exogenous_cho_dual(
  vco2,
  rexp_1,
  rexp_2,
  rexo_1,
  rexo_2,
  co2_cho_ratio = stoich_coefficients$co2_cho_ratio
)
```

## Arguments

- vco2:

  CO2 production: a rate (L/min) or a volume over a period (L).

- rexp_1, rexp_2:

  13C/C of expired CO2 in trials 1 and 2 (atom percent, or delta 13C per
  mil PDB).

- rexo_1, rexo_2:

  13C/C of the substrate ingested in trials 1 and 2, in the same unit.

- co2_cho_ratio:

  L CO2 produced per g of substrate oxidized (default:
  `stoich_coefficients$co2_cho_ratio`, 0.7465 L/g for glucose; Péronnet
  and co-authors use 0.7426 L/g).

## Value

A tibble with `cho_exo` (g/min or g, as `vco2`) and `rendo`, the 13C/C
of the CO2 that comes from endogenous substrates (Eq. 13).

## Details

cho_exo = VCO2 \* ((Rexp1 - Rexp2) / (Rexo1 - Rexo2)) / k

Rendo = (VCO2 \* Rexp1 - cho_exo \* k \* Rexo1) / (VCO2 - cho_exo \* k)

The method assumes that the two trials have the same VCO2, the same mix
of endogenous substrates and the same exogenous oxidation; give the mean
VCO2 of the two trials. The error of the result increases when the two
enrichments are close. In four subjects, Péronnet et al. (1990, Table 2)
found 39 g of glucose oxidized with this method, against 44 to 48 g with
the single-trial equation and an exercise control trial as the
reference.

## References

Péronnet, F., Massicotte, D., Brisson, G., & Hillaire-Marcel, C. (1990).
Use of 13C substrates for metabolic studies in exercise: methodological
considerations. *Journal of Applied Physiology*, *69*(3), 1047-1052.
[doi:10.1152/jappl.1990.69.3.1047](https://doi.org/10.1152/jappl.1990.69.3.1047)

## See also

[`calc_exogenous_cho()`](https://jotremblay.github.io/oxidizr/reference/calc_exogenous_cho.md),
[`vignette("peronnet-methods")`](https://jotremblay.github.io/oxidizr/articles/peronnet-methods.md)

## Examples

``` r
# Worked example of Péronnet et al. (1990, p. 1049): 27.96 g, Rendo 1.09860
calc_exogenous_cho_dual(
  vco2 = 148.9,
  rexp_1 = 1.09818, rexp_2 = 1.10086,
  rexo_1 = 1.09561, rexo_2 = 1.11482,
  co2_cho_ratio = 0.743
)
#> # A tibble: 1 × 2
#>   cho_exo rendo
#>     <dbl> <dbl>
#> 1    28.0  1.10
```
