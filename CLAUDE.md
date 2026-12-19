# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Package Overview

`oxidizr` is an R package for analyzing substrate oxidation during exercise using indirect calorimetry and stable isotope tracers. It calculates carbohydrate, fat, and protein oxidation rates with optional partitioning of exogenous vs endogenous carbohydrate sources using 13C isotope methods.

## Development Commands

```r
# Load package for development
devtools::load_all()

# Run all tests
devtools::test()

# Run a single test file
testthat::test_file("tests/testthat/test-oxidation.R")

# Check package
devtools::check()

# Document (regenerate NAMESPACE and .Rd files)
devtools::document()

# Build package
devtools::build()
```

## Architecture

### S7 Class Hierarchy

The package uses S7 classes (not S4 or R6) for data management. All classes are defined in `R/classes.R`:

- **CalorimetryData** - VO2, VCO2, RER measurements with configurable column mappings
- **IsotopeData** - 13C enrichment data (rexp, rexo, rref, rpla)
- **UreaData** - Sweat/urine urea concentrations for protein oxidation
- **EnvironmentData** - Temperature, humidity, pressure
- **SubjectData** - Subject characteristics and fluid balance
- **OxidationStudy** - Main container combining all data components
- **OxidationResults** - Analysis output (oxidation rates, energy contributions, partitioning)

### Core Calculation Pipeline

1. **Calorimetry** (`R/calorimetry.R`): `read_calorimetry()` → CalorimetryData
2. **Protein oxidation** (`R/protein.R`): `calc_sweat_loss()` → `calc_urea_loss()` → `calc_protein_oxidation()`
3. **Substrate oxidation** (`R/oxidation.R`): `calc_substrate_oxidation()` using stoichiometric equations
4. **Isotope analysis** (`R/isotopes.R`): `calc_rref()` → `calc_exogenous_cho()` → `calc_plasma_cho()`; `calc_exogenous_cho_dual()` for two enrichments
5. **CHO partitioning** (`R/oxidation.R`): `calc_cho_partition()` for exo/endo/muscle/liver sources
6. **Energy yield** (`R/energy.R`): `calc_energy_yield()` → `calc_energy_percent()`

The main workflow function `analyze_oxidation()` orchestrates this pipeline and returns OxidationResults.

### Key Stoichiometric Constants

Computed at build time in `R/oxidizr-package.R` by `oxidation_constants()` from `constant_options` with `gas_yield()` (see `vignette("stoichiometry")`). Defaults:
- CHO: 4.6143 × VCO2 - 3.2746 × VO2 (g/min); glucose at 22.414 L/mol
- Fat: 1.7041 × VO2 - 1.7041 × VCO2 (g/min); dioleoyl-palmitoyl-glycerol C55H102O6 (Livesey & Elia, 1988)
- CO2/CHO ratio: 0.7465 L CO2 per gram glucose oxidized
- Protein: 1.0443 L O2/g, 0.8715 L CO2/g, 2.8660 g protein per g urea (Kleiber's standard protein without sulfur)
- Péronnet constants (k = 0.7426): `oxidation_constants(lipid = "fatty_acid", molar_volume = "real_gas", protein = "livesey_elia", energy = "peronnet_massicotte")`; see `vignette("peronnet-methods")`
- Change an option in `constant_options`, never the derived numbers

### Generic Methods

S7 generics are defined in `R/generics.R`:
- `print()` methods for all classes
- `summary()` for OxidationResults
- `get_data()` to extract underlying tibbles
- `as.data.frame()` conversions

### targets Integration

`R/targets.R` provides helpers for reproducible pipelines:
- `tar_import_data()` - Data import and cleaning
- `tar_oxidation_analysis()` - Full analysis workflow
- `tar_statistical_analysis()` - Mixed ANOVAs (requires afex, emmeans)
- `tar_generate_figures()` - Publication figures

`example_study()` (`R/example.R`) builds a simulated study for examples and tests. Use roxygen2 7.3.3 (the `RoxygenNote` of DESCRIPTION) to regenerate the documentation.

## Code Style

- Use tidyverse functions with native pipe `|>`
- Use `.data[[col]]` pronoun for column references in dplyr
- Validate S7 class inputs with `S7_inherits()`
- Use cli package for user messages (`cli::cli_abort()`, `cli::cli_alert_info()`)
- Return tibbles from calculation functions
- Ensure non-negative oxidation rates with `pmax()`

## Package Maintenance Agents

Custom slash commands for maintaining package quality. Run with `/command-name`.

### Quality Assurance
| Command | Purpose |
|---------|---------|
| `/pkg-check` | Run devtools::check() and fix issues |
| `/pkg-status` | Quick health check (load, tests, git status) |
| `/pkg-audit` | Full audit across all quality dimensions |

### Code Quality
| Command | Purpose |
|---------|---------|
| `/pkg-lint` | Code style and best practices review |
| `/pkg-api` | API design consistency review |
| `/pkg-perf` | Performance profiling and optimization |

### Safety & Dependencies
| Command | Purpose |
|---------|---------|
| `/pkg-security` | Security vulnerability audit |
| `/pkg-deps` | Dependency audit and optimization |

### Documentation & Testing
| Command | Purpose |
|---------|---------|
| `/pkg-docs` | Documentation completeness check |
| `/pkg-tests` | Test coverage and quality analysis |

### Release Management
| Command | Purpose |
|---------|---------|
| `/pkg-cran` | CRAN submission readiness check |
| `/pkg-release` | Prepare for version release |

### Development Workflows
| Command | Purpose |
|---------|---------|
| `/pkg-add-function` | Add new function with proper docs/tests |
| `/pkg-fix-bug` | Systematic bug diagnosis and fix |
| `/pkg-refactor` | Safe code refactoring protocol |
