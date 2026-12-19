# Stoichiometric coefficients

Coefficients that convert gas exchange (L/min) into substrate oxidation
(g/min), from the default
[`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md).
The package computes them when it is built, from balanced reactions. Use
[`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md)
to choose other options.

## Usage

``` r
stoich_coefficients
```

## Format

A named list:

- cho_vo2, cho_vco2:

  CHO (g/min) = cho_vo2 \* VO2 + cho_vco2 \* VCO2

- fat_vo2, fat_vco2:

  Fat (g/min) = fat_vo2 \* VO2 + fat_vco2 \* VCO2

- protein_vo2, protein_vco2:

  L O2 used and L CO2 produced per g protein

- protein_urea:

  g protein oxidized per g urea excreted

- co2_cho_ratio:

  L CO2 per g glucose, the k of the 13C equations

## Details

The gas volumes per gram come from
[`gas_yield()`](https://jotremblay.github.io/oxidizr/reference/gas_yield.md)
at 22.414 L/mol (Livesey & Elia, 1988) for:

- glucose, C6H12O6 + 6 O2 -\> 6 CO2 + 6 H2O (0.7465 L O2 and CO2 per g);

- dioleoyl-palmitoyl-glycerol, the reference fat of Livesey & Elia
  (1988, Table 4) and Elia & Livesey (1992, Table 1), C55H102O6 + 77.5
  O2 -\> 55 CO2 + 51 H2O (2.0212 L O2/g, 1.4344 L CO2/g, RQ 0.7097).

Solving VO2 = 0.7465 CHO + 2.0212 FAT and VCO2 = 0.7465 CHO + 1.4344 FAT
gives CHO = 4.6143 VCO2 - 3.2746 VO2 and FAT = 1.7041 (VO2 - VCO2).

Protein is Kleiber's standard protein (1961, Table 4.2) without its
sulfur, C100H159N26O32, oxidized to urea: C100H159N26O32 + 104.25 O2 -\>
87 CO2 + 13 CO(NH2)2 + 53.5 H2O, that is 1.0443 L O2/g and 0.8715 L
CO2/g (RQ 0.835). The protein is 16.3% N, so 1 g of urea comes from
2.8660 g of protein.

See
[`vignette("stoichiometry")`](https://jotremblay.github.io/oxidizr/articles/stoichiometry.md)
for the reasons behind each choice.

## References

Elia, M., & Livesey, G. (1992). Energy expenditure and fuel selection in
biological systems. *World Review of Nutrition and Dietetics*, *70*,
68-131.

Kleiber, M. (1961). *The Fire of Life: An Introduction to Animal
Energetics*. Wiley.

Livesey, G., & Elia, M. (1988). *The American Journal of Clinical
Nutrition*, *47*(4), 608-628.

Institute of Medicine (2005). National Academies Press.
[doi:10.17226/10490](https://doi.org/10.17226/10490)

Péronnet, F., & Massicotte, D. (1991). *Canadian Journal of Sport
Sciences*, *16*(1), 23-29.

## See also

[`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md),
[`gas_yield()`](https://jotremblay.github.io/oxidizr/reference/gas_yield.md),
[energy_factors](https://jotremblay.github.io/oxidizr/reference/energy_factors.md),
[`vignette("stoichiometry")`](https://jotremblay.github.io/oxidizr/articles/stoichiometry.md)
