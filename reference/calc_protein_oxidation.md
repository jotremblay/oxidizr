# Calculate Protein Oxidation from Urea

Estimate protein oxidation rate from total urea loss.

## Usage

``` r
calc_protein_oxidation(
  urea_loss,
  exercise_duration = 120,
  conversion_factor = stoich_coefficients$protein_urea,
  id_col = "id",
  protocol_col = NULL
)
```

## Arguments

- urea_loss:

  A data frame from calc_urea_loss (or with urea_mass_loss column)

- exercise_duration:

  Exercise duration in minutes (default: 120)

- conversion_factor:

  Grams of protein oxidized per gram of urea excreted (default:
  `stoich_coefficients$protein_urea`, 2.8660)

- id_col:

  Name of the ID column

- protocol_col:

  Name of the protocol column to keep in the output (optional). Keep it
  when protein oxidation differs between protocols.

## Value

A tibble with protein oxidation rates (g/min)

## Details

protein_ox = urea_mass \* conversion_factor / exercise_duration

The default factor comes from Kleiber's standard protein without sulfur,
C100H159N26O32 (16.3% N), whose N leaves as urea: 1 mol of protein
(2237.5 g) gives 13 mol of urea (780.7 g), so 2.8660 g protein per g
urea. With the conventional 16% N (6.25 g protein per g N; Livesey &
Elia, 1988, p. 620), the factor is 2.9154; see
[`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md).
