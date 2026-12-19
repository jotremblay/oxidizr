# Energy conversion factors

Energy released per gram of substrate oxidized (kcal/g), from the
default
[`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md).
The values are the heats of combustion of IOM (2005), Table 5-1, which
repeats Livesey & Elia (1988): glucose 15.56 kJ/g (Table 2), general fat
39.5 kJ/g and protein oxidized in the body 19.68 kJ/g (Table 6; N
excreted as urea, ammonia and creatinine). Telmosse (2022, Table 1) uses
the same values.

## Usage

``` r
energy_factors
```

## Format

A named list with three elements:

- cho:

  Glucose: 3.72 kcal/g

- fat:

  Triacylglycerol: 9.44 kcal/g

- protein:

  Protein oxidized in the body: 4.70 kcal/g

## References

Institute of Medicine (2005). *Dietary Reference Intakes for Energy,
Carbohydrate, Fiber, Fat, Fatty Acids, Cholesterol, Protein, and Amino
Acids*. National Academies Press.
[doi:10.17226/10490](https://doi.org/10.17226/10490)

Livesey, G., & Elia, M. (1988). *The American Journal of Clinical
Nutrition*, *47*(4), 608-628.

## See also

[`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md),
[stoich_coefficients](https://jotremblay.github.io/oxidizr/reference/stoich_coefficients.md),
[`vignette("stoichiometry")`](https://jotremblay.github.io/oxidizr/articles/stoichiometry.md)
