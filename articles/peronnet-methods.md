# 13C-Glucose Methods of Péronnet and Co-authors

This vignette states the computations that François Péronnet and
co-authors used in their studies of 13C-labelled carbohydrate ingested
during exercise. It gives, for each computation, the published equation,
the oxidizr function that applies it, and the differences between the
published constants and the defaults of oxidizr. The data are simulated
by
[`example_study()`](https://jotremblay.github.io/oxidizr/reference/example_study.md).

``` r

library(oxidizr)
study <- example_study()
```

## Summary of the correspondence

| Computation | Published equation | oxidizr |
|----|----|----|
| Protein oxidation | urea in urine and sweat; 2.9 g protein per g urea; 1.010 L O2/g and 0.843 L CO2/g (Péronnet et al., 1998) | [`calc_sweat_loss()`](https://jotremblay.github.io/oxidizr/reference/calc_sweat_loss.md), [`calc_urea_loss()`](https://jotremblay.github.io/oxidizr/reference/calc_urea_loss.md), [`calc_protein_oxidation()`](https://jotremblay.github.io/oxidizr/reference/calc_protein_oxidation.md); `oxidation_constants(protein = "livesey_elia")` |
| Total glucose | 4.5850 VCO2 - 3.2255 VO2, nonprotein (Péronnet et al., 1998, Eq. 1) | [`calc_substrate_oxidation()`](https://jotremblay.github.io/oxidizr/reference/calc_substrate_oxidation.md); `lipid = "fatty_acid"`, `molar_volume = "real_gas"` |
| Fat | 1.6946 VO2 - 1.7012 VCO2, nonprotein (Eq. 2) | same |
| Exogenous glucose | VCO2 \[(Rexp - Rref) / (Rexo - Rref)\] / k, k = 0.7426 L/g (Eq. 3) | [`calc_exogenous_cho()`](https://jotremblay.github.io/oxidizr/reference/calc_exogenous_cho.md) |
| Plasma glucose | VCO2 \[(Rexp - Rref) / (Rglu - Rref)\] / k (Eq. 5) | [`calc_plasma_cho()`](https://jotremblay.github.io/oxidizr/reference/calc_plasma_cho.md) |
| Muscle glycogen | total glucose - plasma glucose | [`calc_cho_partition()`](https://jotremblay.github.io/oxidizr/reference/calc_cho_partition.md), column `cho_mus` |
| Glucose from the liver | plasma glucose - exogenous glucose | [`calc_cho_partition()`](https://jotremblay.github.io/oxidizr/reference/calc_cho_partition.md), column `cho_liv` |
| Two enrichments | VCO2 \[(Rexp1 - Rexp2) / (Rexo1 - Rexo2)\] / k (Péronnet et al., 1990, Eq. 11) | [`calc_exogenous_cho_dual()`](https://jotremblay.github.io/oxidizr/reference/calc_exogenous_cho_dual.md) |
| CO2 recovery | k1 x k2, k2 = 0.8 at rest and 1.0 in exercise (Burelle et al., 1999) | argument `co2_recovery` |
| Energy | 3.8683, 9.7460 and 4.704 kcal/g for glucose, fat and protein | `energy = "peronnet_massicotte"` |

## Constants

Péronnet & Massicotte (1991, Table 1) compute the gas volumes with the
molar volumes of real gases: 22.3858 L/mol for O2 and 22.2966 L/mol for
CO2. Their fat is the mean fatty acid of human adipose tissue,
C17.2702H32.7142O2. The oxidation of 1 g of glucose then produces 0.7426
L of CO2, the constant k of the 13C equations. The following call builds
this set of constants.

``` r

peronnet <- oxidation_constants(
  lipid = "fatty_acid", molar_volume = "real_gas",
  protein = "livesey_elia", energy = "peronnet_massicotte"
)
peronnet
#> <oxidation_constants>
#>   lipid         mean fatty acid C17.2702H32.7142O2
#>                 Péronnet & Massicotte (1991), Table 1
#>   molar volume  O2 22.3858, CO2 22.2966 L/mol (real gases)
#>                 Péronnet & Massicotte (1991), Table 1
#>   protein       general values: 19.68 kJ/g, 19.48 kJ/L O2, RQ 0.835
#>                 Livesey & Elia (1988), Table 6; 6.25 g/g N: p. 620
#>   energy        3.8683 / 9.7460 / 4.70 kcal/g (37 degrees C)
#>                 Péronnet & Massicotte (1991), Table 1; protein: IOM (2005)
#>   CHO (g/min) = 4.5865 VCO2 - 3.2269 VO2
#>   Fat (g/min) = 1.6951 VO2 - 1.7019 VCO2
#>   Protein: 1.0103 L O2/g, 0.8436 L CO2/g, 2.9154 g per g urea
#>   13C: k = 0.7426 L CO2 per g glucose
```

The coefficients differ from the published ones (4.5850, 3.2255, 1.6946
and 1.7012) by less than 0.05 percent. The published coefficients come
from the gas volumes per gram rounded to four decimals; oxidizr does not
round them.

The defaults of oxidizr are different: an ideal-gas molar volume of
22.414 L/mol, dioleoyl-palmitoyl-glycerol as the fat, Kleiber’s standard
protein, and the energy values of the Institute of Medicine (2005).
[`vignette("stoichiometry")`](https://jotremblay.github.io/oxidizr/articles/stoichiometry.md)
gives the reasons.
[`compare_constants()`](https://jotremblay.github.io/oxidizr/reference/compare_constants.md)
computes the results with both sets.

``` r

compare_constants(
  study,
  sets = list(oxidizr = oxidation_constants(), peronnet = peronnet),
  vars = c("cho_total", "fat_total", "cho_exo"),
  by = "protocol", control_protocol = "Water", time_range = c(60, 120)
)[, c("set", "protocol", "n", "cho_total_mean", "fat_total_mean", "cho_exo_mean")]
#> # A tibble: 4 × 6
#>   set      protocol     n cho_total_mean fat_total_mean cho_exo_mean
#>   <chr>    <chr>    <int>          <dbl>          <dbl>        <dbl>
#> 1 oxidizr  Glucose      8           2.63          0.424        0.785
#> 2 oxidizr  Water        8           2.15          0.598      NaN    
#> 3 peronnet Glucose      8           2.70          0.404        0.789
#> 4 peronnet Water        8           2.21          0.578      NaN
```

The constant k of the default set is 0.7465 L/g. Exogenous glucose
oxidation is therefore 0.5 percent lower with the default set than with
k = 0.7426 L/g.

## Reference composition of expired CO2

The equation for exogenous glucose assumes that the 13C/C of the CO2
from endogenous substrates is equal to Rref. Péronnet et al. (1990)
showed that this assumption fails in North American subjects. Exercise
increases the proportion of carbohydrate oxidized, endogenous
carbohydrate contains more 13C than fat, and the 13C/C of expired CO2
increases without any ingestion.

Three designs limit the resulting error.

1.  **Control trial.** The subject exercises without the labelled
    substrate, and Rref is the composition of expired CO2 at each time
    point (Couture et al., 2002; Caron et al., 2004; Harvey et al.,
    2007). In oxidizr, `control_protocol` names this trial. With glucose
    of low enrichment, this design still overestimated oxidation by 10
    to 20 percent, because glucose ingestion itself changes the
    endogenous substrate mix (Péronnet et al., 1990).
2.  **High enrichment.** With glucose artificially enriched to +50 per
    mil or more, the change in expired CO2 from the tracer is many times
    larger than the 1 to 2 per mil change in the background (Péronnet et
    al., 1993). The value at rest before ingestion can then be the
    reference (Péronnet et al., 1998; Burelle et al., 1999). In oxidizr,
    store this value in the `rref` table of `IsotopeData` and omit
    `control_protocol`.
3.  **Two enrichments.** Two trials differ only by the enrichment of the
    substrate. The background cancels out (next section).

The example study contains a control trial and a rest value, so both
references can be compared. The simulated background increases by 0.3
per mil from rest to exercise.

``` r

control <- analyze_oxidation(study, control_protocol = "Water",
                             time_range = c(60, 120), validate = FALSE)
rest <- analyze_oxidation(study, time_range = c(60, 120), validate = FALSE)

dplyr::bind_rows(
  control_trial = summarize_oxidation(control@oxidation_rates, vars = "cho_exo", by = "protocol"),
  rest_value = summarize_oxidation(rest@oxidation_rates, vars = "cho_exo", by = "protocol"),
  .id = "reference"
) |>
  dplyr::filter(protocol == "Glucose") |>
  dplyr::select(reference, n, cho_exo_mean, cho_exo_sd)
#> # A tibble: 2 × 4
#>   reference         n cho_exo_mean cho_exo_sd
#>   <chr>         <int>        <dbl>      <dbl>
#> 1 control_trial     8        0.785     0.0968
#> 2 rest_value        8        0.795     0.0828
```

With glucose at +50 per mil, the rest reference increases the computed
oxidation by about 1 percent. The same 0.3 per mil shift produces a much
larger error with glucose of natural enrichment (about -11 per mil),
because the denominator Rexo - Rref is then about 13 per mil instead of
75 per mil.

## Two enrichments

Péronnet et al. (1990, Eq. 11 to 13) compute the oxidation from two
trials with different enrichments of the ingested substrate. The
function reproduces the worked example of the paper (p. 1049): 27.96 g
of glucose and an endogenous 13C/C of 1.09860 percent.

``` r

calc_exogenous_cho_dual(
  vco2 = 148.9,                          # L over the period
  rexp_1 = 1.09818, rexp_2 = 1.10086,    # expired CO2, 13C/C in percent
  rexo_1 = 1.09561, rexo_2 = 1.11482,    # ingested glucose
  co2_cho_ratio = 0.743
)
#> # A tibble: 1 × 2
#>   cho_exo rendo
#>     <dbl> <dbl>
#> 1    28.0  1.10
```

The method assumes that VCO2, the endogenous substrate mix and the
exogenous oxidation are the same in the two trials. Péronnet et
al. (1993) reported inconsistent individual results with this method,
and recommended one trial with a high enrichment when the cost of the
tracer allows it.

## Units of isotopic composition

The mass balance is exact with 13C/C (atom percent). Delta 13C is
proportional to 13C/12C.
[`delta_to_atom_percent()`](https://jotremblay.github.io/oxidizr/reference/delta_to_atom_percent.md)
converts with the PDB standard (13C/12C = 0.0112372), the value used in
these papers.

``` r

delta_to_atom_percent(c(-21.05, 291.9))   # 1.08810 and 1.43096 (Péronnet et al., 1993)
#> [1] 1.088096 1.430960
```

Delta values entered directly in the equations underestimate the
oxidation by about 0.0011 percent for each per mil of difference between
the substrate and the expired CO2: 0.07 percent with a substrate at +50
per mil, and 0.4 to 0.5 percent at +400 per mil. Convert to atom percent
when the substrate is highly enriched.

## Equilibration delay and CO2 recovery

Labelled CO2 produced in the tissues mixes with the bicarbonate pool
before it appears in expired gas. Péronnet and co-authors therefore
compute the 13C rates only after 30 min (Burelle et al., 1999; Caron et
al., 2004; Harvey et al., 2007) or 40 min of exercise (Péronnet et al.,
1998; Couture et al., 2002).
[`analyze_oxidation()`](https://jotremblay.github.io/oxidizr/reference/analyze_oxidation.md)
reports the number of rows before `equilibration` (default: 30 min);
`time_range` excludes them.

During moderate or intense exercise, the recovery of labelled CO2 in
expired gas is close to 100 percent (Pallikarakis et al., 1991). At
rest, about 20 percent is retained. Burelle et al. (1999) divide by a
recovery of 0.8 at rest and 1.0 during exercise; the argument
`co2_recovery` applies this factor.

## Sources of the glucose oxidized

With the 13C/C of plasma glucose, the papers compute the oxidation of
plasma glucose, then two differences (Péronnet et al., 1998):

- muscle glycogen, oxidized directly or through the lactate shuttle:
  total glucose minus plasma glucose;
- glucose released from the liver: plasma glucose minus exogenous
  glucose.

The reference in the plasma glucose equation is the background of
expired CO2, in the numerator and in the denominator. VCO2 in the 13C
equations is the measured value, not corrected for protein oxidation
(Couture et al., 2002). oxidizr applies both rules.

``` r

glucose <- control@oxidation_rates[control@oxidation_rates$protocol == "Glucose", ]
summarize_oxidation(
  glucose, by = "time",
  vars = c("cho_total", "cho_exo", "cho_pla", "cho_liv", "cho_mus")
)[, c("time", "n", "cho_total_mean", "cho_exo_mean", "cho_pla_mean", "cho_liv_mean", "cho_mus_mean")]
#> # A tibble: 3 × 7
#>    time     n cho_total_mean cho_exo_mean cho_pla_mean cho_liv_mean cho_mus_mean
#>   <dbl> <int>          <dbl>        <dbl>        <dbl>        <dbl>        <dbl>
#> 1    60     8           2.68        0.672        1.000        0.328         1.68
#> 2    90     8           2.62        0.807        1.11         0.298         1.51
#> 3   120     8           2.60        0.875        1.14         0.264         1.46
```

``` r

plot_energy_contribution(control)
```

![Stacked bars of the percent contribution of each substrate to the
energy yield, by
protocol.](peronnet-methods_files/figure-html/unnamed-chunk-8-1.png)

Two limits of these differences are stated in the papers. Liver glucose
oxidation is not liver glucose output, because plasma glucose also has
non-oxidative fates (Burelle et al., 1999). Muscle glycogen oxidation
includes glycogen from non-working muscles, and no reference method
exists to validate it (Harvey et al., 2007).

## Differences between the papers and oxidizr

- **Default constants.** oxidizr does not use the Péronnet constants by
  default. Use the constant set shown above to reproduce a published
  analysis.
- **Fraction of plasma glucose from the drink.** Péronnet et al. (1998,
  Eq.
  4.  take the plasma glucose composition at rest as the reference.
      [`calc_fexo()`](https://jotremblay.github.io/oxidizr/reference/calc_fexo.md)
      takes the `rref` given by the user; give the plasma baseline to
      follow the paper.
- **Negative rates.** oxidizr reports net rates and does not set
  negative values to 0.
- **Two labelled substrates.** The method of Péronnet et al. (1993,
  *Journal of Applied Physiology*) for two substrates ingested together
  requires three trials. oxidizr does not implement it.

## References

Burelle, Y., Péronnet, F., Charpentier, S., Lavoie, C., Hillaire-Marcel,
C., & Massicotte, D. (1999). Oxidation of an oral \[13C\]glucose load at
rest and prolonged exercise in trained and sedentary subjects. *Journal
of Applied Physiology*, *86*(1), 52-60.
<https://doi.org/10.1152/jappl.1999.86.1.52>

Caron, A., Lavoie, C., Péronnet, F., Hillaire-Marcel, C., & Massicotte,
D. (2004). Oxidation of \[13C\]glucose ingested before and/or during
prolonged exercise. *European Journal of Applied Physiology*, *91*(2-3),
217-223. <https://doi.org/10.1007/s00421-003-0977-1>

Couture, S., Massicotte, D., Lavoie, C., Hillaire-Marcel, C., &
Péronnet, F. (2002). Oral \[13C\]glucose and endogenous energy substrate
oxidation during prolonged treadmill running. *Journal of Applied
Physiology*, *92*(3), 1255-1260.
<https://doi.org/10.1152/japplphysiol.00437.2001>

Harvey, C. R., Frew, R., Massicotte, D., Péronnet, F., & Rehrer, N. J.
(2007). Muscle glycogen oxidation during prolonged exercise measured
with oral \[13C\]glucose: comparison with changes in muscle glycogen
content. *Journal of Applied Physiology*, *102*(5), 1773-1779.
<https://doi.org/10.1152/japplphysiol.00690.2006>

Massicotte, D., Péronnet, F., Pitre, C., Adopo, E., Brisson, G. R., &
Hillaire-Marcel, C. (1993). Exogenous 13C glucose oxidation during
exercise: North American vs Western European studies. *European Journal
of Applied Physiology*, *67*(5), 402-407.
<https://doi.org/10.1007/BF00376455>

Pallikarakis, N., Sphiris, N., & Lefebvre, P. (1991). Influence of the
bicarbonate pool and on the occurrence of 13CO2 in exhaled air.
*European Journal of Applied Physiology*, *63*(3-4), 179-183.
<https://doi.org/10.1007/BF00233844>

Péronnet, F., & Massicotte, D. (1991). Table of nonprotein respiratory
quotient: an update. *Canadian Journal of Sport Sciences*, *16*(1),
23-29.

Péronnet, F., Massicotte, D., Brisson, G., & Hillaire-Marcel, C. (1990).
Use of 13C substrates for metabolic studies in exercise: methodological
considerations. *Journal of Applied Physiology*, *69*(3), 1047-1052.
<https://doi.org/10.1152/jappl.1990.69.3.1047>

Péronnet, F., Adopo, E., Massicotte, D., Brisson, G., & Hillaire-Marcel,
C. (1993). Comparison of two methods for computing exogenous substrate
oxidation using 13C-labeling. *Medicine and Science in Sports and
Exercise*, *25*(2), 297-302.

Péronnet, F., Adopo, E., Massicotte, D., Brisson, G. R., &
Hillaire-Marcel, C. (1993). Method for computing the oxidation of two
13C-substrates ingested simultaneously during exercise. *Journal of
Applied Physiology*, *75*(3), 1419-1422.
<https://doi.org/10.1152/jappl.1993.75.3.1419>

Péronnet, F., Rhéaume, N., Lavoie, C., Hillaire-Marcel, C., &
Massicotte, D. (1998). Oral \[13C\]glucose oxidation during prolonged
exercise after high- and low-carbohydrate diets. *Journal of Applied
Physiology*, *85*(2), 723-730.
<https://doi.org/10.1152/jappl.1998.85.2.723>
