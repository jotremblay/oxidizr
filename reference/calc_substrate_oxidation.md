# Calculate Substrate Oxidation

Calculate carbohydrate and fat oxidation rates from indirect calorimetry
using stoichiometric equations.

## Usage

``` r
calc_substrate_oxidation(
  calo,
  protein_ox = NULL,
  coefficients = stoich_coefficients,
  na_protein_action = c("mean", "zero", "error")
)
```

## Arguments

- calo:

  A CalorimetryData object

- protein_ox:

  Optional protein oxidation data (from calc_protein_oxidation)

- coefficients:

  Stoichiometric coefficients (default: stoich_coefficients)

- na_protein_action:

  How to handle NA values in protein oxidation data. One of:

  - `"mean"` (default): Replace NA with group mean, then 0 if all NA

  - `"zero"`: Replace NA with 0 (assume negligible protein contribution)

  - `"error"`: Raise an error if any NA values are present

## Value

A tibble with CHO and fat oxidation rates (g/min)

## Details

The coefficients come from
[stoich_coefficients](https://jotremblay.github.io/oxidizr/reference/stoich_coefficients.md),
which solves the balanced oxidation reactions of glucose and
dioleoyl-palmitoyl-glycerol (see
[`vignette("stoichiometry")`](https://jotremblay.github.io/oxidizr/articles/stoichiometry.md)).
With the default coefficients:

Non-protein gas exchange:

- VO2np = VO2 - protein_ox \* 1.0443

- VCO2np = VCO2 - protein_ox \* 0.8715

Substrate oxidation:

- CHO (g/min) = 4.6143 \* VCO2np - 3.2746 \* VO2np

- Fat (g/min) = 1.7041 \* VO2np - 1.7041 \* VCO2np

The rates are net rates and are not truncated at zero. A negative fat
oxidation (nonprotein RER above 1) estimates net lipogenesis, and a
negative CHO oxidation (nonprotein RER below the RQ of fat) estimates
net gluconeogenesis or a measurement problem (Frayn, 1983).

If `protein_ox` is a data frame, it is joined by the ID column, and also
by the protocol column when both tables have it. Each calorimetry row
must match at most one protein row.

### NA Handling Strategies

When protein oxidation data contains NA values, the `na_protein_action`
parameter controls behavior:

- **"mean"**: Imputes missing values with the mean of available protein
  oxidation values. If all values are NA, uses 0. This preserves the
  group average contribution but may not be appropriate for studies with
  large inter-subject variability.

- **"zero"**: Treats missing protein oxidation as zero contribution.
  Appropriate when protein contribution is expected to be negligible (\<
  5% of total energy) or when conservative estimates are preferred.

- **"error"**: Raises an error if any NA values are present. Recommended
  for automated pipelines where missing data should halt processing.

## Examples

``` r
if (FALSE) { # \dontrun{
# Basic calculation (assuming negligible protein contribution)
ox <- calc_substrate_oxidation(calo_data)

# With protein correction
protein <- calc_protein_oxidation(urea_loss)
ox <- calc_substrate_oxidation(calo_data, protein_ox = protein)

# Strict mode for automated pipelines
ox <- calc_substrate_oxidation(calo_data, protein_ox = protein,
                               na_protein_action = "error")
} # }
```
