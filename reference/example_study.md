# Simulated Example Study

Build a small simulated crossover study, for examples, vignettes and
tests. Each subject exercises for 120 min in two trials: one with
ingestion of 13C-glucose (`"Glucose"`) and one with water (`"Water"`,
the control trial). The values are simulated, not measured. Their
magnitudes follow the studies of Péronnet and co-authors: glucose from
maize enriched to +50 per mil delta 13C PDB (Péronnet et al., 1998), gas
exchange and breath samples every 30 min, plasma glucose 13C in the
glucose trial, and urea in urine and sweat over the exercise period.

## Usage

``` r
example_study(n = 8, seed = 1)
```

## Arguments

- n:

  Number of subjects (default: 8).

- seed:

  Seed of the random number generator (default: 1). The function
  restores the state of the generator when it returns.

## Value

An
[OxidationStudy](https://jotremblay.github.io/oxidizr/reference/OxidationStudy.md)
object with calorimetry (VO2 and VCO2 in L/min at 30, 60, 90 and 120
min), isotope data (expired CO2 and plasma glucose in delta 13C per mil
PDB, the composition of the ingested glucose, and each subject's breath
value at rest before ingestion in the `rref` table), urea, environment
and subject data.

## References

Péronnet, F., Rhéaume, N., Lavoie, C., Hillaire-Marcel, C., &
Massicotte, D. (1998). Oral \[13C\]glucose oxidation during prolonged
exercise after high- and low-carbohydrate diets. *Journal of Applied
Physiology*, *85*(2), 723-730.
[doi:10.1152/jappl.1998.85.2.723](https://doi.org/10.1152/jappl.1998.85.2.723)

## Examples

``` r
study <- example_study()
study
#> 
#> ── OxidationStudy ──────────────────────────────────────────────────────────────
#> 
#> ── Components ──
#> 
#> ✔ Calorimetry: 64 observations
#> ✔ Isotope data: present
#> ✔ Urea data: present
#> ✔ Environment data: present
#> ✔ Subject data: 16 records
#> • Protocols:

results <- analyze_oxidation(study, control_protocol = "Water", validate = FALSE)
#> 
#> ── Analyzing Oxidation ─────────────────────────────────────────────────────────
#> ℹ Calculating protein oxidation from urea
#> ℹ Calculating substrate oxidation
#> ℹ Calculating exogenous CHO oxidation
#> ℹ Calculating energy contributions
#> ℹ Propagating uncertainty (linear): rref_subject
#> ✔ Analysis complete
summarize_oxidation(results@oxidation_rates, by = "protocol",
                    vars = c("cho_total", "fat_total", "cho_exo"))
#> # A tibble: 2 × 20
#>   protocol     n cho_total_mean cho_total_sd cho_total_se cho_total_ci_low
#>   <chr>    <int>          <dbl>        <dbl>        <dbl>            <dbl>
#> 1 Glucose      8           2.67        0.297       0.105              2.42
#> 2 Water        8           2.24        0.247       0.0875             2.04
#> # ℹ 14 more variables: cho_total_ci_high <dbl>, fat_total_mean <dbl>,
#> #   fat_total_sd <dbl>, fat_total_se <dbl>, fat_total_ci_low <dbl>,
#> #   fat_total_ci_high <dbl>, cho_exo_mean <dbl>, cho_exo_sd <dbl>,
#> #   cho_exo_se <dbl>, cho_exo_ci_low <dbl>, cho_exo_ci_high <dbl>,
#> #   cho_total_u_sys <dbl>, fat_total_u_sys <dbl>, cho_exo_u_sys <dbl>
```
