# Choose the Constants of the Calculations

Build the set of constants that every calculation step uses: the CHO and
fat equations, the protein gas exchange and urea factor, the CO2 yield
of glucose for the 13C equations, and the energy per gram. Each part has
documented options; the defaults are those of oxidizr. Give the result
to
[`analyze_oxidation()`](https://jotremblay.github.io/oxidizr/reference/analyze_oxidation.md)
(argument `constants`), or compare several sets with
[`compare_constants()`](https://jotremblay.github.io/oxidizr/reference/compare_constants.md).

## Usage

``` r
oxidation_constants(
  lipid = "diop",
  molar_volume = "livesey_elia",
  protein = "kleiber",
  energy = "iom"
)
```

## Arguments

- lipid:

  The lipid whose oxidation reaction sets the fat equation:

  `"diop"`

  :   (default) dioleoyl-palmitoyl-glycerol C55H102O6, the reference fat
      of Livesey & Elia (1988, Table 4) and Elia & Livesey (1992, Table
      1), close to the average triacylglycerol of human adipose tissue
      (Péronnet & Massicotte, 1991): RQ 0.7097.

  `"tag_type"`

  :   TAG-type C53.4H99.2O6 of Telmosse (2022, p. 20), chosen to match
      IOM (2005, Table 5-1): RQ 0.710.

  `"tripalmitin"`

  :   tripalmitin C51H98O6, the fat of Kleiber (1961, Table 5.6): RQ
      0.703.

  `"pos"`

  :   palmitoyl-stearoyl-oleoyl-glycerol C55H104O6, used by Frayn (1983)
      and Ferrannini (1988).

  `"fatty_acid"`

  :   the mean fatty acid of human adipose tissue, C17.2702H32.7142O2,
      of Péronnet & Massicotte (1991, Table 1), also used by Jeukendrup
      & Wallis (2005).

- molar_volume:

  The volume of one mole of O2 and CO2 at STPD:

  `"livesey_elia"`

  :   (default) 22.414 L/mol for both gases (Livesey & Elia, 1988).
      Glucose has an RQ of 1.

  `"ideal_22.4"`

  :   22.4 L/mol for both gases (Telmosse, 2022, p. 17).

  `"real_gas"`

  :   22.3858 L/mol for O2 and 22.2966 L/mol for CO2, the real-gas
      values of Péronnet & Massicotte (1991, Table 1). Glucose has an RQ
      of 0.996, so CHO increases by about 2 percent and fat decreases by
      about 5 percent at RER 0.92.

- protein:

  The protein gas exchange and urea factor:

  `"kleiber"`

  :   (default) Kleiber's standard protein (1961, Table 4.2: 53% C, 7%
      H, 16% N, 23% O, 1% S) without its sulfur, which Kleiber (p. 85)
      judged small enough to neglect: C100H159N26O32, oxidized to urea
      at the chosen molar volume. RQ 0.835; 16.3% N, so 6.14 g protein
      per g N.

  `"livesey_elia"`

  :   the general values of Livesey & Elia (1988, Table 6): 19.68 kJ/g /
      19.48 kJ/L O2 = 1.0103 L O2/g, RQ 0.835; 6.25 g protein per g N
      (p. 620), so 2.9154 g protein per g urea.

  `"protein_type"`

  :   the protein-type C89H148.5O32N23.5 of Telmosse (2022, pp. 21-22),
      oxidized to urea, at the chosen molar volume.

  `"telmosse_table1"`

  :   1.0075 L O2/g, 0.8443 L CO2/g and 2.915 g per g urea (Telmosse,
      2022, Table 1), the values of earlier oxidizr versions.

- energy:

  The energy per gram of CHO, fat and protein:

  `"iom"`

  :   (default) 3.72, 9.44 and 4.70 kcal/g: IOM (2005, Table 5-1), which
      repeats Livesey & Elia (1988, Tables 2 and 6).

  `"peronnet_massicotte"`

  :   3.8683 kcal/g for glucose and 9.7460 kcal/g for the mean fatty
      acid at 37 degrees C (Péronnet & Massicotte, 1991, Table 1);
      protein 4.70 kcal/g. Use it with `lipid = "fatty_acid"`.

## Value

A list of class `oxidation_constants` with the elements of
[stoich_coefficients](https://jotremblay.github.io/oxidizr/reference/stoich_coefficients.md),
`energy` (a list like
[energy_factors](https://jotremblay.github.io/oxidizr/reference/energy_factors.md)),
`molar_volume` (L/mol of O2, CO2 and water vapor), `molar_mass` (g/mol
of O2, CO2 and H2O, from the atomic weights of Péronnet & Massicotte,
1991) and `choices` (the option of each part). Water vapor uses the same
molar volume as O2 and CO2 when those are equal, and 22.414 L/mol when
they differ.

## References

Elia, M., & Livesey, G. (1992). Energy expenditure and fuel selection in
biological systems. *World Review of Nutrition and Dietetics*, *70*,
68-131.

Ferrannini, E. (1988). The theoretical bases of indirect calorimetry: a
review. *Metabolism*, *37*(3), 287-301.

Frayn, K. N. (1983). Calculation of substrate oxidation rates in vivo
from gaseous exchange. *Journal of Applied Physiology*, *55*(2),
628-634.

Institute of Medicine (2005). *Dietary Reference Intakes for Energy,
Carbohydrate, Fiber, Fat, Fatty Acids, Cholesterol, Protein, and Amino
Acids*. National Academies Press.
[doi:10.17226/10490](https://doi.org/10.17226/10490)

Jeukendrup, A. E., & Wallis, G. A. (2005). Measurement of substrate
oxidation during exercise by means of gas exchange measurements.
*International Journal of Sports Medicine*, *26*(Suppl 1), S28-S37.

Kleiber, M. (1961). *The Fire of Life: An Introduction to Animal
Energetics*. Wiley.

Livesey, G., & Elia, M. (1988). *The American Journal of Clinical
Nutrition*, *47*(4), 608-628.

Péronnet, F., & Massicotte, D. (1991). *Canadian Journal of Sport
Sciences*, *16*(1), 23-29.

Telmosse, E. (2022). *Contribution des glucides exogènes à la fourniture
d’énergie lors d’un effort prolongé : analyse par régression multiple*.
Mémoire de maîtrise, Université de Montréal.

## See also

[stoich_coefficients](https://jotremblay.github.io/oxidizr/reference/stoich_coefficients.md),
[`compare_constants()`](https://jotremblay.github.io/oxidizr/reference/compare_constants.md),
[`vignette("stoichiometry")`](https://jotremblay.github.io/oxidizr/articles/stoichiometry.md)

## Examples

``` r
oxidation_constants()
#> <oxidation_constants>
#>   lipid         dioleoyl-palmitoyl-glycerol C55H102O6
#>                 Livesey & Elia (1988), Table 4; Elia & Livesey (1992), Table 1
#>   molar volume  22.414 L/mol (ideal gas)
#>                 Livesey & Elia (1988), p. 609
#>   protein       Kleiber's standard protein without S, C100H159N26O32, N to urea
#>                 Kleiber (1961), Table 4.2 and p. 85; formula of Elia & Livesey (1992), Table 1, without S
#>   energy        3.72 / 9.44 / 4.70 kcal/g
#>                 IOM (2005), Table 5-1 = Livesey & Elia (1988), Tables 2 and 6
#>   CHO (g/min) = 4.6143 VCO2 - 3.2746 VO2
#>   Fat (g/min) = 1.7041 VO2 - 1.7041 VCO2
#>   Protein: 1.0443 L O2/g, 0.8715 L CO2/g, 2.8660 g per g urea
#>   13C: k = 0.7465 L CO2 per g glucose

# The equations of Péronnet & Massicotte (1991) and Jeukendrup & Wallis (2005)
oxidation_constants(lipid = "fatty_acid", molar_volume = "real_gas")
#> <oxidation_constants>
#>   lipid         mean fatty acid C17.2702H32.7142O2
#>                 Péronnet & Massicotte (1991), Table 1
#>   molar volume  O2 22.3858, CO2 22.2966 L/mol (real gases)
#>                 Péronnet & Massicotte (1991), Table 1
#>   protein       Kleiber's standard protein without S, C100H159N26O32, N to urea
#>                 Kleiber (1961), Table 4.2 and p. 85; formula of Elia & Livesey (1992), Table 1, without S
#>   energy        3.72 / 9.44 / 4.70 kcal/g
#>                 IOM (2005), Table 5-1 = Livesey & Elia (1988), Tables 2 and 6
#>   CHO (g/min) = 4.5865 VCO2 - 3.2269 VO2
#>   Fat (g/min) = 1.6951 VO2 - 1.7019 VCO2
#>   Protein: 1.0430 L O2/g, 0.8669 L CO2/g, 2.8660 g per g urea
#>   13C: k = 0.7426 L CO2 per g glucose
```
