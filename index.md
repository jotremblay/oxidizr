# oxidizr

Substrate Oxidation Analysis During Exercise

## Overview

`oxidizr` is an R package for analyzing substrate oxidation during
exercise using indirect calorimetry and stable isotope tracers. It
provides:

- **S7 classes** for structured data management
- **Oxidation calculations** for carbohydrate, fat, and protein
- **13C isotope analysis** for exogenous/endogenous CHO partitioning
- **Publication-ready plots** using ggplot2
- **Formatted tables** using gt
- **Quarto report templates** for reproducible analysis

## Installation

``` r

# install.packages("pak")
pak::pak("jotremblay/oxidizr")
```

The documentation is at <https://jotremblay.github.io/oxidizr/>.

## Example with simulated data

[`example_study()`](https://jotremblay.github.io/oxidizr/reference/example_study.md)
builds a simulated crossover study: 120 min of exercise with ingestion
of 13C-glucose or water (the control trial).

``` r

library(oxidizr)

study <- example_study()
results <- analyze_oxidation(study, control_protocol = "Water", time_range = c(60, 120))

summarize_oxidation(results@oxidation_rates, by = "protocol")
plot_energy_contribution(results)
```

## Quick Start with your data

``` r

library(oxidizr)

# Create a study from your data
study <- oxidation_study(
  calorimetry = read_calorimetry("vo2_data.csv"),
  isotopes = IsotopeData(rexp = rexp_df, rexo = rexo_df, rref = rref_df),
  subjects = subject_info
)

# Analyze oxidation
results <- analyze_oxidation(study, time_range = c(30, 120))

# Visualize
plot_energy_contribution(results)
plot_cho_partition(results)

# Generate tables
tbl_oxidation_summary(results, by = "protocol")

# Render report
render_oxidation_report(results, output_file = "my_analysis.html")
```

## Key Functions

### Data Import

- [`read_calorimetry()`](https://jotremblay.github.io/oxidizr/reference/read_calorimetry.md) -
  Import calorimetry data from various formats
- [`oxidation_study()`](https://jotremblay.github.io/oxidizr/reference/oxidation_study.md) -
  Create an OxidationStudy object

### Calculations

- [`calc_substrate_oxidation()`](https://jotremblay.github.io/oxidizr/reference/calc_substrate_oxidation.md) -
  Calculate CHO and fat oxidation rates
- [`calc_protein_oxidation()`](https://jotremblay.github.io/oxidizr/reference/calc_protein_oxidation.md) -
  Calculate protein oxidation from urea losses
- [`calc_exogenous_cho()`](https://jotremblay.github.io/oxidizr/reference/calc_exogenous_cho.md) -
  Calculate exogenous CHO from 13C tracers
- [`calc_cho_partition()`](https://jotremblay.github.io/oxidizr/reference/calc_cho_partition.md) -
  Partition CHO sources (exo/endo, muscle/liver)
- [`analyze_oxidation()`](https://jotremblay.github.io/oxidizr/reference/analyze_oxidation.md) -
  Main analysis workflow

### Visualization

- [`plot_oxidation_timecourse()`](https://jotremblay.github.io/oxidizr/reference/plot_oxidation_timecourse.md) -
  Time course of oxidation rates
- [`plot_energy_contribution()`](https://jotremblay.github.io/oxidizr/reference/plot_energy_contribution.md) -
  Stacked bar chart of energy sources
- [`plot_cho_partition()`](https://jotremblay.github.io/oxidizr/reference/plot_cho_partition.md) -
  CHO source partitioning
- [`plot_isotope_enrichment()`](https://jotremblay.github.io/oxidizr/reference/plot_isotope_enrichment.md) -
  13C enrichment over time

### Tables

- [`tbl_subjects()`](https://jotremblay.github.io/oxidizr/reference/tbl_subjects.md) -
  Subject characteristics
- [`tbl_oxidation_summary()`](https://jotremblay.github.io/oxidizr/reference/tbl_oxidation_summary.md) -
  Summary statistics
- [`tbl_energy_contribution()`](https://jotremblay.github.io/oxidizr/reference/tbl_energy_contribution.md) -
  Energy contributions by substrate

## S7 Classes

- `CalorimetryData` - VO2, VCO2, RER measurements
- `IsotopeData` - 13C enrichment data
- `UreaData` - Protein oxidation inputs
- `EnvironmentData` - Temperature, humidity, pressure
- `OxidationStudy` - Main container for study data
- `OxidationResults` - Analysis output

## Key Formulas

### Stoichiometric equations

The package derives its coefficients from balanced oxidation reactions
at 22.414 L/mol (Livesey & Elia, 1988):

- glucose: C6H12O6 + 6 O2 -\> 6 CO2 + 6 H2O (0.7465 L O2 and CO2 per g)
- fat: dioleoyl-palmitoyl-glycerol, the reference fat of Livesey & Elia
  (1988): C55H102O6 + 77.5 O2 -\> 55 CO2 + 51 H2O (2.0212 L O2 and
  1.4344 L CO2 per g, RQ 0.7097)
- protein: Kleiber’s (1961) standard protein without sulfur, oxidized to
  urea: C100H159N26O32 + 104.25 O2 -\> 87 CO2 + 13 CO(NH2)2 + 53.5 H2O
  (1.0443 L O2 and 0.8715 L CO2 per g, RQ 0.835; 2.8660 g protein per g
  urea)

&nbsp;

    CHO (g/min) = 4.6143 * VCO2 - 3.2746 * VO2
    Fat (g/min) = 1.7041 * VO2 - 1.7041 * VCO2

The rates are net rates and are not truncated at zero: a negative fat
oxidation (nonprotein RER above 1) is reported as computed.

[`gas_yield()`](https://jotremblay.github.io/oxidizr/reference/gas_yield.md)
computes the gas volumes for any formula, and
[`vignette("stoichiometry")`](https://jotremblay.github.io/oxidizr/articles/stoichiometry.md)
gives the reasoning and sources for each choice.
[`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md)
lets you choose another lipid, molar volume, protein factors or energy
values, and
[`compare_constants()`](https://jotremblay.github.io/oxidizr/reference/compare_constants.md)
shows how much the choice changes the results.

### Uncertainty

[`analyze_oxidation()`](https://jotremblay.github.io/oxidizr/reference/analyze_oxidation.md)
propagates measurement uncertainty
([`oxidation_uncertainty()`](https://jotremblay.github.io/oxidizr/reference/oxidation_uncertainty.md))
and reports, for each rate, its standard uncertainty and its systematic
part.
[`uncertainty_budget()`](https://jotremblay.github.io/oxidizr/reference/uncertainty_budget.md)
ranks the sources, and summaries report SD, SE or a t-based CI with the
subject as the unit. See
[`vignette("uncertainty")`](https://jotremblay.github.io/oxidizr/articles/uncertainty.md).

### Exogenous CHO from 13C

The Mosora equation divides by k, the CO2 produced per gram of glucose,
from the same glucose reaction (6 x 22.414 / 180.16 = 0.7465 L/g).

    CHOexo = VCO2 * ((Rexp - Rref) / (Rexo - Rref)) / 0.7465

Péronnet and co-authors use k = 0.7426 L/g (real-gas molar volume of
CO2).
[`vignette("peronnet-methods")`](https://jotremblay.github.io/oxidizr/articles/peronnet-methods.md)
compares each computation with their papers, and shows how to reproduce
their constants, the reference at rest, the two-enrichment method
([`calc_exogenous_cho_dual()`](https://jotremblay.github.io/oxidizr/reference/calc_exogenous_cho_dual.md))
and the CO2 recovery factor.

## References

- **Institute of Medicine, Food and Nutrition Board.** (2005). *Dietary
  Reference Intakes for Energy, Carbohydrate, Fiber, Fat, Fatty Acids,
  Cholesterol, Protein, and Amino Acids*. National Academies Press.
- **Livesey, G., & Elia, M.** (1988). Estimation of energy expenditure,
  net carbohydrate utilization, and net fat oxidation and synthesis by
  indirect calorimetry: evaluation of errors with special reference to
  the detailed composition of fuels. *The American Journal of Clinical
  Nutrition*, *47*(4), 608–628.
- **Péronnet, F., Massicotte, D., Brisson, G., & Hillaire-Marcel, C.**
  (1990). Use of 13C substrates for metabolic studies in exercise:
  methodological considerations. *Journal of Applied Physiology*,
  *69*(3), 1047–1052. <https://doi.org/10.1152/jappl.1990.69.3.1047>
- **Péronnet, F., Rhéaume, N., Lavoie, C., Hillaire-Marcel, C., &
  Massicotte, D.** (1998). Oral \[13C\]glucose oxidation during
  prolonged exercise after high- and low-carbohydrate diets. *Journal of
  Applied Physiology*, *85*(2), 723–730.
  <https://doi.org/10.1152/jappl.1998.85.2.723>
- **Péronnet, F., & Massicotte, D.** (1991). Table of nonprotein
  respiratory quotient: an update. *Canadian Journal of Sport Sciences =
  Journal Canadien Des Sciences Du Sport*, *16*(1), 23–29.
- **Telmosse, E.** (2022). *Contribution des glucides exogènes à la
  fourniture d’énergie lors d’un effort prolongé : analyse par
  régression multiple*. Mémoire de maîtrise, Université de Montréal.

## License

MIT
