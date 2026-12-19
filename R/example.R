#' Simulated Example Study
#'
#' Build a small simulated crossover study, for examples, vignettes and tests.
#' Each subject exercises for 120 min in two trials: one with ingestion of
#' 13C-glucose (`"Glucose"`) and one with water (`"Water"`, the control
#' trial). The values are simulated, not measured. Their magnitudes follow
#' the studies of Péronnet and co-authors: glucose from maize enriched to +50
#' per mil delta 13C PDB (Péronnet et al., 1998), gas exchange and breath
#' samples every 30 min, plasma glucose 13C in the glucose trial, and urea in
#' urine and sweat over the exercise period.
#'
#' @param n Number of subjects (default: 8).
#' @param seed Seed of the random number generator (default: 1). The
#'   function restores the state of the generator when it returns.
#'
#' @return An [OxidationStudy] object with calorimetry (VO2 and VCO2 in L/min
#'   at 30, 60, 90 and 120 min), isotope data (expired CO2 and plasma glucose
#'   in delta 13C per mil PDB, the composition of the ingested glucose, and
#'   each subject's breath value at rest before ingestion in the `rref`
#'   table), urea, environment and subject data.
#' @export
#'
#' @references
#'   Péronnet, F., Rhéaume, N., Lavoie, C., Hillaire-Marcel, C., &
#'   Massicotte, D. (1998). Oral \[13C\]glucose oxidation during prolonged
#'   exercise after high- and low-carbohydrate diets. *Journal of Applied
#'   Physiology*, *85*(2), 723-730. \doi{10.1152/jappl.1998.85.2.723}
#'
#' @examples
#' study <- example_study()
#' study
#'
#' results <- analyze_oxidation(study, control_protocol = "Water", validate = FALSE)
#' summarize_oxidation(results@oxidation_rates, by = "protocol",
#'                     vars = c("cho_total", "fat_total", "cho_exo"))
example_study <- function(n = 8, seed = 1) {
  if (!is.numeric(n) || length(n) != 1 || n < 2) {
    cli::cli_abort("{.arg n} must be a number of at least 2.")
  }
  # Keep the caller's random number stream unchanged
  old_seed <- if (exists(".Random.seed", envir = globalenv())) {
    get(".Random.seed", envir = globalenv())
  }
  on.exit({
    if (is.null(old_seed)) {
      suppressWarnings(rm(".Random.seed", envir = globalenv()))
    } else {
      assign(".Random.seed", old_seed, envir = globalenv())
    }
  })
  set.seed(seed)

  ids <- seq_len(n)
  protocols <- c("Glucose", "Water")
  times <- c(30, 60, 90, 120)
  delta_exo <- 50
  grid <- expand.grid(id = ids, protocol = protocols, time = times,
                      stringsAsFactors = FALSE)
  grid <- grid[order(grid$id, grid$protocol, grid$time), ]
  rownames(grid) <- NULL
  glucose <- grid$protocol == "Glucose"
  step <- match(grid$time, times)

  # Gas exchange: RER decreases with time, less with glucose ingestion
  vo2_subject <- stats::rnorm(n, 2.8, 0.25)
  rer <- ifelse(glucose, c(0.925, 0.915, 0.910, 0.905)[step],
                c(0.905, 0.885, 0.870, 0.860)[step]) +
    stats::rnorm(n, 0, 0.012)[grid$id] + stats::rnorm(nrow(grid), 0, 0.006)
  vo2 <- vo2_subject[grid$id] * (1 + 0.01 * (step - 1)) + stats::rnorm(nrow(grid), 0, 0.03)
  calo <- data.frame(grid, vo2 = round(vo2, 3), vco2 = round(vo2 * rer, 3))

  # Breath 13CO2: background of each subject, +0.3 per mil during exercise;
  # the labelled glucose provides an increasing fraction of the CO2
  rest <- stats::rnorm(n, -24.5, 0.5)
  background <- rest[grid$id] + 0.3 + stats::rnorm(nrow(grid), 0, 0.15)
  f_exo_co2 <- c(0.12, 0.20, 0.24, 0.26)[step] * stats::rnorm(n, 1, 0.10)[grid$id]
  rexp <- data.frame(
    grid,
    rexp = round(ifelse(glucose, background + f_exo_co2 * (delta_exo - background), background), 2)
  )

  # Plasma glucose 13C in the glucose trial: 55 to 80 percent from the drink
  f_exo_pla <- c(0.55, 0.70, 0.76, 0.80)[step] * stats::rnorm(n, 1, 0.05)[grid$id]
  rpla <- data.frame(grid, rpla = round(rest[grid$id] + f_exo_pla * (delta_exo - rest[grid$id]), 2))
  rpla <- rpla[glucose, ]
  rownames(rpla) <- NULL

  trials <- expand.grid(id = ids, protocol = protocols, stringsAsFactors = FALSE)
  trials <- trials[order(trials$id, trials$protocol), ]
  rownames(trials) <- NULL
  isotopes <- IsotopeData(
    rexp = rexp,
    rexo = data.frame(protocol = protocols, rexo = c(delta_exo, NA)),
    rref = data.frame(trials, rref = round(rest[trials$id] + stats::rnorm(nrow(trials), 0, 0.15), 2)),
    rpla = rpla,
    protocol_col = "protocol"
  )

  mass <- stats::rnorm(n, 72, 8)
  subjects <- data.frame(
    trials,
    initial_body_mass = round(mass[trials$id], 2),
    final_body_mass = round(mass[trials$id] - stats::rnorm(nrow(trials), 0.75, 0.15), 2),
    water_ingested = 1000,
    saline = 0,
    urine = round(stats::rnorm(nrow(trials), 160, 30))
  )
  urea <- data.frame(
    trials,
    sweat_urea = round(stats::rnorm(nrow(trials), 8, 1.5), 1),   # mmol/L
    urine_urea = round(stats::rnorm(nrow(trials), 230, 40))      # mmol/L
  )
  environment <- data.frame(trials, temperature = 21, humidity = 45, pressure = 760)

  OxidationStudy(
    calorimetry = CalorimetryData(data = calo, protocol_col = "protocol"),
    isotopes = isotopes,
    urea = UreaData(data = urea),
    environment = EnvironmentData(data = environment),
    subjects = SubjectData(data = subjects, protocol_col = "protocol")
  )
}
