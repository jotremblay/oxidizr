# Gas Exchange per Gram of Substrate

Volumes of O2 used and CO2 produced by the complete oxidation of 1 g of
a substrate CcHhOo, from the balanced reaction CcHhOo + (c + h/4 - o/2)
O2 -\> c CO2 + h/2 H2O.

## Usage

``` r
gas_yield(formula, molar_volume = 22.414)
```

## Arguments

- formula:

  Named numeric vector of atom counts, for example
  `c(C = 6, H = 12, O = 6)`. Counts can be fractional for an average
  formula such as the TAG-type `c(C = 53.4, H = 99.2, O = 6)`.

- molar_volume:

  Molar volume of the gases (L/mol, STPD). Give one value for both
  gases, or `c(O2 = , CO2 = )` for separate values. Default: 22.414
  L/mol, the ideal-gas value used by Livesey & Elia (1988).

## Value

A named numeric vector: `o2` (L O2/g) and `co2` (L CO2/g).

## References

Livesey, G., & Elia, M. (1988). Estimation of energy expenditure, net
carbohydrate utilization, and net fat oxidation and synthesis by
indirect calorimetry: evaluation of errors with special reference to the
detailed composition of fuels. *The American Journal of Clinical
Nutrition*, *47*(4), 608-628.

Péronnet, F., & Massicotte, D. (1991). Table of nonprotein respiratory
quotient: an update. *Canadian Journal of Sport Sciences*, *16*(1),
23-29.

## Examples

``` r
gas_yield(c(C = 6, H = 12, O = 6))         # glucose
#>        o2       co2 
#> 0.7464794 0.7464794 
gas_yield(c(C = 53.4, H = 99.2, O = 6))    # TAG-type (Telmosse, 2022)
#>       o2      co2 
#> 2.012885 1.429363 

# Real-gas molar volumes reproduce Péronnet & Massicotte (1991), Table 1
gas_yield(c(C = 6, H = 12, O = 6), molar_volume = c(O2 = 22.3858, CO2 = 22.2966))
#>        o2       co2 
#> 0.7455402 0.7425695 
```
