# Isotope Data Class

S7 class for storing 13C isotope enrichment data for tracer studies.

## Arguments

- rexp:

  Data frame with the 13C isotopic composition of expired CO2. Use one
  unit for every table: delta 13C (per mil PDB), or 13C/C (atom
  percent). The equations are ratios of differences, so both units give
  the same result within 0.6 percent for a substrate up to +500 per mil
  (see
  [`vignette("peronnet-methods")`](https://jotremblay.github.io/oxidizr/articles/peronnet-methods.md)
  and
  [`delta_to_atom_percent()`](https://jotremblay.github.io/oxidizr/reference/delta_to_atom_percent.md)).

- rexo:

  Data frame with exogenous substrate 13C enrichment

- rref:

  Data frame with a measured reference (background) 13C composition of
  expired CO2, for example each subject's value at rest before the first
  ingestion of the labelled substrate (Péronnet et al., 1998).
  [`analyze_oxidation()`](https://jotremblay.github.io/oxidizr/reference/analyze_oxidation.md)
  uses it when no `control_protocol` is given. Its key columns can be
  the ID, protocol and time columns.

- rpla:

  Data frame with plasma glucose 13C enrichment (optional)

- id_col:

  Name of the subject ID column

- time_col:

  Name of the time column

- protocol_col:

  Name of the protocol column (optional)

- rexp_col:

  Name of the rexp column in rexp data frame (default: "rexp")

- rexo_col:

  Name of the rexo column in rexo data frame (default: "rexo")

- rref_col:

  Name of the rref column in rref data frame (default: "rref")

- rpla_col:

  Name of the rpla column in rpla data frame (default: "rpla")

## Value

An IsotopeData S7 object
