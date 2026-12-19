# Convert Between Delta 13C and Atom Percent

Convert the 13C isotopic composition between delta 13C (per mil,
relative to the PDB standard) and 13C/C (atom percent, 13C atoms per 100
C atoms).

## Usage

``` r
delta_to_atom_percent(delta, r_standard = 0.0112372)

atom_percent_to_delta(atom_percent, r_standard = 0.0112372)
```

## Arguments

- delta:

  Delta 13C (per mil PDB).

- r_standard:

  13C/12C of the standard (default: 0.0112372, PDB; Craig, 1957), the
  value used by Péronnet and co-authors.

- atom_percent:

  13C/C in atom percent.

## Value

A numeric vector.

## Details

R = r_standard \* (1 + delta / 1000) is the 13C/12C ratio, and atom
percent = 100 \* R / (1 + R). These equations reproduce the pairs
printed by Péronnet et al. (1993): +291.9 per mil is 1.43096 percent and
-21.05 per mil is 1.08810 percent.

The mass balance of
[`calc_exogenous_cho()`](https://jotremblay.github.io/oxidizr/reference/calc_exogenous_cho.md)
is exact with 13C/C. Delta values are an approximation, because delta is
proportional to 13C/12C. The relative error of the computed oxidation is
about 0.0011 percent per per mil of the difference between the substrate
and the expired CO2: less than 0.1 percent for a substrate at +50 per
mil and 0.4 to 0.5 percent at +400 per mil.

## References

Craig, H. (1957). Isotopic standards for carbon and oxygen and
correction factors for mass-spectrometric analysis of carbon dioxide.
*Geochimica et Cosmochimica Acta*, *12*(1-2), 133-149.

Péronnet, F., Adopo, E., Massicotte, D., Brisson, G., & Hillaire-Marcel,
C. (1993). Comparison of two methods for computing exogenous substrate
oxidation using 13C-labeling. *Medicine and Science in Sports and
Exercise*, *25*(2), 297-302.

## Examples

``` r
delta_to_atom_percent(c(-21.05, 291.9))
#> [1] 1.088096 1.430960
atom_percent_to_delta(1.43096)
#> [1] 291.8999
```
