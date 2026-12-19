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
  `stoich_coefficients$protein_urea`, 2.9154)

- id_col:

  Name of the ID column

- protocol_col:

  Name of the protocol column to keep in the output (optional). Keep it
  when protein oxidation differs between protocols.

## Value

A tibble with protein oxidation rates (g/min)

## Details

protein_ox = urea_mass \* conversion_factor / exercise_duration

The default factor assumes that protein contains 16% N, that is 6.25 g
protein per g N (Livesey & Elia, 1988, p. 620), and that all of this N
leaves as urea, which is 46.646% N: 6.25 x 0.46646 = 2.9154 g protein
per g urea. Telmosse (2022, p. 22) obtains 2.915 from the protein-type
C89H148.5O32N23.5: the oxidation of 2057.5 g of protein gives 705 g of
urea, that is 0.343 g of urea per g of protein (1 / 0.343 = 2.915).
