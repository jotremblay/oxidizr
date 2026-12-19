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
  1.0443 L/g for Kleiber's standard protein without sulfur oxidized to
  urea)

- vco2_factor:

  L CO2 produced per g protein (default:
  `stoich_coefficients$protein_vco2`, 0.8715 L/g, RQ 0.835)

## Value

A tibble with VO2p and VCO2p values
