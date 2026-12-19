# Aggregate Calorimetry Data

Aggregate calorimetry measurements by subject, time, and optionally
protocol.

## Usage

``` r
aggregate_calorimetry(calo, by = NULL, fun = mean)
```

## Arguments

- calo:

  A CalorimetryData object

- by:

  Character vector of grouping columns (uses id_col, time_col,
  protocol_col by default)

- fun:

  Aggregation function (default: mean)

## Value

A CalorimetryData object with aggregated data

## Details

The result also holds, for each group, the SD and the number of
non-missing replicates of each gas (`<vo2_col>_sd`, `<vo2_col>_n`, and
the same for VCO2), the correlation of the VO2 and VCO2 replicates
(`gas_cor`) and the number of rows (`n_replicates`).
[`oxidation_uncertainty()`](https://jotremblay.github.io/oxidizr/reference/oxidation_uncertainty.md)
uses them for the uncertainty of each mean (SD / sqrt(n), with the
correlation).
