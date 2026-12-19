# Calculate Protein Contribution to Gas Exchange

Calculate the VO2 and VCO2 attributable to protein oxidation.

## Usage

``` r
calc_protein_gas_exchange(
  protein_ox,
  vo2_factor = stoich_coefficients$protein_vo2,
  vco2_factor = stoich_coefficients$protein_vco2
)
```

## Arguments

- protein_ox:

  Protein oxidation rate (g/min) - vector or data frame

- vo2_factor:

  L O2 used per g protein (default: `stoich_coefficients$protein_vo2`,
  1.0103 L/g: 19.68 kJ/g divided by 19.48 kJ/L O2, Livesey & Elia, 1988,
  Table 6)

- vco2_factor:

  L CO2 produced per g protein (default:
  `stoich_coefficients$protein_vco2`, 0.8436 L/g: vo2_factor times RQ
  0.835)

## Value

A tibble with VO2p and VCO2p values
