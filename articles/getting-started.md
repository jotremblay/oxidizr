# Getting Started with oxidizr

## Introduction

The `oxidizr` package provides tools for analyzing substrate oxidation
during exercise using indirect calorimetry and stable isotope tracers.
This vignette demonstrates the basic workflow for analyzing oxidation
data.

## Installation

``` r

# Install from local source
devtools::install("path/to/oxidizr")

# Or from GitHub (when available)
# remotes::install_github("jtremblay/oxidizr")
```

## Basic Workflow

### 1. Load the Package

``` r

library(oxidizr)
library(ggplot2)
```

### 2. Create Sample Data

For this example, we’ll create some simulated calorimetry data:

``` r

# Simulated calorimetry data
calo_df <- data.frame(
  id = rep(1:5, each = 4),
  protocol = rep(c("Control", "Treatment"), each = 10),
  time = rep(c(30, 60, 90, 120), 5),
  vo2 = rnorm(20, mean = 2.5, sd = 0.2),
  vco2 = rnorm(20, mean = 2.3, sd = 0.2)
)

# Preview the data
head(calo_df)
#>   id protocol time      vo2     vco2
#> 1  1  Control   30 2.219991 2.393631
#> 2  1  Control   60 2.551063 2.372590
#> 3  1  Control   90 2.012547 2.039091
#> 4  1  Control  120 2.498886 2.447555
#> 5  2  Control   30 2.624311 2.677701
#> 6  2  Control   60 2.729682 2.280511
```

### 3. Create a CalorimetryData Object

The first step is to wrap your data in an S7 class:

``` r

calo <- CalorimetryData(
  data = calo_df,
  id_col = "id",
  time_col = "time",
  vo2_col = "vo2",
  vco2_col = "vco2",
  vo2_unit = "L/min",
  protocol_col = "protocol"
)

# Print summary
print(calo)
#> 
#> ── CalorimetryData ─────────────────────────────────────────────────────────────
#> • Subjects: 5
#> • Time points: 4
#> • Observations: 20
#> • VO2 unit: L/min
#> • Protocols: Control, Treatment
```

### 4. Calculate Substrate Oxidation

Use the
[`calc_substrate_oxidation()`](https://jotremblay.github.io/oxidizr/reference/calc_substrate_oxidation.md)
function to calculate CHO and fat oxidation:

``` r

oxidation <- calc_substrate_oxidation(calo)

# View results
head(oxidation)
#> # A tibble: 6 × 10
#>      id  time protocol cho_total fat_total protein_ox   rer rer_np vo2_lmin
#>   <int> <dbl> <chr>        <dbl>     <dbl>      <dbl> <dbl>  <dbl>    <dbl>
#> 1     1    30 Control       3.78   -0.296           0 1.08   1.08      2.22
#> 2     1    60 Control       2.59    0.304           0 0.930  0.930     2.55
#> 3     1    90 Control       2.82   -0.0452          0 1.01   1.01      2.01
#> 4     1   120 Control       3.11    0.0875          0 0.979  0.979     2.50
#> 5     2    30 Control       3.76   -0.0910          0 1.02   1.02      2.62
#> 6     2    60 Control       1.58    0.765           0 0.835  0.835     2.73
#> # ℹ 1 more variable: vco2_lmin <dbl>
```

### 5. Calculate Energy Contributions

Convert oxidation rates to energy yield and percentages:

``` r

energy <- calc_energy_yield(oxidation)
energy <- calc_energy_percent(energy)

# View energy percentages
energy |>
  dplyr::select(id, time, pct_cho_total, pct_fat, e_total) |>
  head()
#> # A tibble: 6 × 5
#>      id  time pct_cho_total pct_fat e_total
#>   <int> <dbl>         <dbl>   <dbl>   <dbl>
#> 1     1    30         125.   -24.8     11.3
#> 2     1    60          77.1   22.9     12.5
#> 3     1    90         104.    -4.25    10.1
#> 4     1   120          93.3    6.66    12.4
#> 5     2    30         107.    -6.54    13.1
#> 6     2    60          44.9   55.1     13.1
```

### 6. Visualize Results

#### Time Course Plot

``` r

plot_oxidation_timecourse(oxidation, substrate = "all", by = "protocol")
```

![](getting-started_files/figure-html/plot-timecourse-1.png)

#### RER Plot

``` r

plot_rer_timecourse(oxidation, by = "protocol")
```

![](getting-started_files/figure-html/plot-rer-1.png)

#### Energy Contribution Bar Chart

``` r

# Create results object for plotting
results <- OxidationResults(
  oxidation_rates = as.data.frame(oxidation),
  energy_contributions = as.data.frame(energy)
)

plot_energy_contribution(results, by = "protocol")
```

![](getting-started_files/figure-html/plot-energy-1.png)

### 7. Summary Tables

Create publication-ready tables:

``` r

tbl_oxidation_summary(results, by = "protocol")
```

| **protocol** | **n** | Total CHO (g/min) | Fat (g/min) | Protein (g/min) |
|----|----|----|----|----|
| Control | 3 | 2.42 ± 0.81 | 0.30 ± 0.32 | 0.00 ± 0.00 |
| Treatment | 3 | 2.72 ± 0.41 | 0.22 ± 0.15 | 0.00 ± 0.00 |
| Mean ± SD; n = number of subjects. |  |  |  |  |

## Advanced: Using Isotope Tracers

For studies using 13C-labeled substrates, you can calculate exogenous
carbohydrate oxidation:

``` r

# Create isotope data
iso_data <- IsotopeData(
  rexp = rexp_df,    # Expired CO2 enrichment
  rexo = rexo_df,    # Exogenous substrate enrichment
  rref = rref_df,    # Reference enrichment
  rpla = rpla_df     # Plasma glucose enrichment (optional)
)

# Create study object
study <- oxidation_study(
  calorimetry = calo,
  isotopes = iso_data
)

# Run complete analysis
results <- analyze_oxidation(
  study,
  time_range = c(30, 120),
  control_protocol = "Control"
)

# Plot CHO partitioning
plot_cho_partition(results, by = "protocol")
```

## Key Formulas

### Stoichiometric Equations

The coefficients come from the balanced oxidation reactions of glucose
and of dioleoyl-palmitoyl-glycerol (C55H102O6), the reference fat of
Livesey & Elia (1988), with a molar volume of 22.414 L/mol. Protein is
Kleiber’s standard protein without sulfur, oxidized to urea (1.0443 L O2
and 0.8715 L CO2 per g). The rates are net rates and are not truncated
at zero. See
[`vignette("stoichiometry")`](https://jotremblay.github.io/oxidizr/articles/stoichiometry.md)
for the derivation and the reasons for each choice.

**Carbohydrate oxidation:**
``` math
CHO\ (g/min) = 4.6143 \times VCO_2 - 3.2746 \times VO_2
```

**Fat oxidation:**
``` math
Fat\ (g/min) = 1.7041 \times VO_2 - 1.7041 \times VCO_2
```

### Exogenous CHO from Isotopes

The exogenous CHO equation divides by the CO2 produced per gram of
glucose, 0.7465 L/g, from the same glucose reaction.

``` math
CHO_{exo} = \frac{VCO_2 \times (R_{exp} - R_{ref})}{(R_{exo} - R_{ref}) \times 0.7465}
```

### Energy Factors

Default energy conversion factors (kcal/g) are the heats of combustion
of Institute of Medicine (2005, Table 5-1), which repeat Livesey & Elia
(1988): - Carbohydrate (glucose): 3.72 - Fat: 9.44 - Protein: 4.70

## References

- **Institute of Medicine, Food and Nutrition Board.** (2005). *Dietary
  Reference Intakes for Energy, Carbohydrate, Fiber, Fat, Fatty Acids,
  Cholesterol, Protein, and Amino Acids*. National Academies Press.
- **Livesey, G., & Elia, M.** (1988). Estimation of energy expenditure,
  net carbohydrate utilization, and net fat oxidation and synthesis by
  indirect calorimetry: evaluation of errors with special reference to
  the detailed composition of fuels. *The American Journal of Clinical
  Nutrition*, *47*(4), 608–628.
- **Péronnet, F., & Massicotte, D.** (1991). Table of nonprotein
  respiratory quotient: an update. *Canadian Journal of Sport Sciences =
  Journal Canadien Des Sciences Du Sport*, *16*(1), 23–29.
- **Telmosse, E.** (2022). *Contribution des glucides exogènes à la
  fourniture d’énergie lors d’un effort prolongé : analyse par
  régression multiple*. Mémoire de maîtrise, Université de Montréal.

## Session Info

``` r

sessionInfo()
#> R version 4.6.2 (2026-10-29)
#> Platform: x86_64-pc-linux-gnu
#> Running under: Ubuntu 26.04.1 LTS
#> 
#> Matrix products: default
#> BLAS:   /usr/lib/x86_64-linux-gnu/openblas-pthread/libblas.so.3 
#> LAPACK: /usr/lib/x86_64-linux-gnu/openblas-pthread/libopenblasp-r0.3.32.so;  LAPACK version 3.12.0
#> 
#> locale:
#>  [1] LC_CTYPE=C.UTF-8       LC_NUMERIC=C           LC_TIME=C.UTF-8       
#>  [4] LC_COLLATE=C.UTF-8     LC_MONETARY=C.UTF-8    LC_MESSAGES=C.UTF-8   
#>  [7] LC_PAPER=C.UTF-8       LC_NAME=C              LC_ADDRESS=C          
#> [10] LC_TELEPHONE=C         LC_MEASUREMENT=C.UTF-8 LC_IDENTIFICATION=C   
#> 
#> time zone: UTC
#> tzcode source: system (glibc)
#> 
#> attached base packages:
#> [1] stats     graphics  grDevices utils     datasets  methods   base     
#> 
#> other attached packages:
#> [1] ggplot2_4.0.5 oxidizr_0.1.0
#> 
#> loaded via a namespace (and not attached):
#>  [1] gt_1.4.0           sass_0.5.0         utf8_1.2.6         generics_0.1.4    
#>  [5] tidyr_1.3.2        xml2_1.6.0         stringi_1.8.9      digest_0.6.39     
#>  [9] magrittr_2.0.5     evaluate_1.0.5     grid_4.6.2         RColorBrewer_1.1-3
#> [13] fastmap_1.2.0      jsonlite_2.0.0     slider_0.3.3       purrr_1.3.0       
#> [17] scales_1.4.0       textshaping_1.1.0  jquerylib_0.1.4    cli_3.6.6         
#> [21] rlang_1.3.0        litedown_1.1       withr_3.0.3        cachem_1.1.0      
#> [25] yaml_2.3.12        otel_0.3.0         tools_4.6.2        dplyr_1.2.1       
#> [29] forcats_1.0.1      vctrs_0.7.4        R6_2.6.1           lifecycle_1.0.5   
#> [33] stringr_1.6.0      fs_2.1.0           htmlwidgets_1.6.4  ragg_1.6.0        
#> [37] pkgconfig_2.0.3    desc_1.4.3         warp_0.2.3         pkgdown_2.2.1     
#> [41] pillar_1.11.1      bslib_0.12.0       gtable_0.3.6       glue_1.8.1        
#> [45] systemfonts_1.3.6  xfun_0.64          tibble_3.3.1       tidyselect_1.2.1  
#> [49] knitr_1.52         farver_2.1.2       htmltools_0.5.9    rmarkdown_2.32    
#> [53] labeling_0.4.3     compiler_4.6.2     S7_1.0.1           markdown_2.1
```
