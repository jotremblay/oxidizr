# Calculate Energy Yield

Convert substrate oxidation rates (g/min) to energy yield (kcal/min).

## Usage

``` r
calc_energy_yield(
  oxidation,
  cho_factor = energy_factors$cho,
  fat_factor = energy_factors$fat,
  protein_factor = energy_factors$protein
)
```

## Arguments

- oxidation:

  A data frame with oxidation rates (from calc_substrate_oxidation)

- cho_factor:

  Energy per gram CHO (default: `energy_factors$cho`, 3.72 kcal/g)

- fat_factor:

  Energy per gram fat (default: `energy_factors$fat`, 9.44 kcal/g)

- protein_factor:

  Energy per gram protein (default: `energy_factors$protein`, 4.70
  kcal/g)

## Value

A tibble with energy yield columns added

## Details

Default energy factors
([energy_factors](https://jotremblay.github.io/oxidizr/reference/energy_factors.md);
IOM, 2005, Table 5-1, which repeats Livesey & Elia, 1988):

- Carbohydrate: 3.72 kcal/g (glucose, 15.56 kJ/g)

- Fat: 9.44 kcal/g (general triacylglycerol, 39.5 kJ/g)

- Protein: 4.70 kcal/g (protein oxidized in the body, 19.68 kJ/g)

These values can be customized for specific substrates.
