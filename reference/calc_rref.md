# Calculate Reference Enrichment (Rref)

Calculate baseline 13C enrichment from control/placebo condition. This
represents the natural 13C abundance in expired CO2.

## Usage

``` r
calc_rref(isotopes, control_protocol, by_time = TRUE, by_subject = FALSE)
```

## Arguments

- isotopes:

  An IsotopeData object

- control_protocol:

  Name of the control/placebo protocol

- by_time:

  Logical, calculate Rref at each time point (default: TRUE)

- by_subject:

  Logical, calculate one Rref for each subject from their own control
  trial (default: FALSE). Use it in crossover studies: it removes the
  between-subject spread of the background enrichment from the error of
  each subject. With FALSE, every subject gets the control-group mean.

## Value

A tibble with Rref values: `rref`, `rref_sd` (SD over the control
observations of each group) and `n` (number of non-missing values), with
the time column and, if `by_subject`, the ID column.
