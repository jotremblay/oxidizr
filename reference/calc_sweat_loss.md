# Calculate Sweat Loss

Estimate sweat loss from a body-mass balance: body mass change, fluid
intake, urine output, and respiratory gas and water losses.

## Usage

``` r
calc_sweat_loss(
  subjects,
  calo,
  environment,
  exercise_duration = 120,
  baseline_water_ml = 0,
  ve_vo2_ratio = 25,
  constants = oxidation_constants()
)
```

## Arguments

- subjects:

  A SubjectData object with mass and fluid data

- calo:

  A CalorimetryData object for respiratory calculations

- environment:

  An EnvironmentData object for vapor pressure calculations

- exercise_duration:

  Exercise duration in minutes (default: 120)

- baseline_water_ml:

  Water intake in mL that is not in the water column of SubjectData,
  added to the fluid balance (default: 0).

- ve_vo2_ratio:

  Ventilation to VO2 ratio used to estimate minute ventilation when VE
  data is not available (default: 25). Typical range during moderate
  exercise is 20-30.

- constants:

  The constants of the calculations, from
  [`oxidation_constants()`](https://jotremblay.github.io/oxidizr/reference/oxidation_constants.md)
  (default: the oxidizr defaults). The balance reads `molar_volume`
  (L/mol of O2, CO2 and water vapor) and `molar_mass` (g/mol of O2, CO2
  and H2O).

## Value

A tibble with the ID column, the protocol column (if any) and
`sweat_loss` (kg)

## Details

sweat (kg) = initial mass + (water + baseline water + saline) / 1000

- (expired CO2 mass - O2 mass taken up + respiratory water) / 1000

- urine / 1000 - final mass

Expired CO2, O2 taken up and respiratory water are converted from STPD
litres to grams with the molar volume and the molar masses of
`constants`. The defaults are 22.414 L/mol and the masses from the
atomic weights of Péronnet & Massicotte (1991): O2 31.9988, CO2 44.0098
and H2O 18.01528 g/mol.

Urine is the volume (mL) passed between the two weighings, read from the
`urine` entry of `subjects@fluid_cols`. If that column is absent, urine
is taken as 0 mL. When SubjectData has a protocol column, the balance is
computed for each subject and protocol.
