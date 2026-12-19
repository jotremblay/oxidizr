# Calculate Fraction Exogenous (Fexo)

Calculate the fraction of plasma glucose derived from exogenous sources.

## Usage

``` r
calc_fexo(isotopes, rref)
```

## Arguments

- isotopes:

  An IsotopeData object (must include rpla)

- rref:

  Reference enrichment value or data frame

## Value

A tibble with Fexo values (%)

## Details

Fexo = ((Rpla - Rref) / (Rexo - Rref)) \* 100

Where Rpla is the 13C enrichment of plasma glucose.

Péronnet et al. (1998, Eq. 4) and Burelle et al. (1999, Eq. 4) take, as
the reference of this equation, the composition of plasma glucose at
rest before ingestion, not the background of expired CO2. The two values
did not differ significantly in their subjects. To follow the papers,
give the plasma glucose baseline as `rref`.
