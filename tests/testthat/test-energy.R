# Tests for energy calculations

test_that("calc_energy_yield calculates correctly", {
  ox <- data.frame(
    id = 1:2,
    cho_total = c(2.0, 2.5),
    fat_total = c(0.5, 0.4),
    protein_ox = c(0.1, 0.12)
  )

  energy <- calc_energy_yield(ox)

  # Check energy columns created
  expect_true("e_cho_total" %in% names(energy))
  expect_true("e_fat" %in% names(energy))
  expect_true("e_protein" %in% names(energy))
  expect_true("e_total" %in% names(energy))

  # Check calculations
  expect_equal(energy$e_cho_total, ox$cho_total * 3.72)
  expect_equal(energy$e_fat, ox$fat_total * 9.44)
  expect_equal(energy$e_protein, ox$protein_ox * 4.70)
})

test_that("calc_energy_yield uses custom factors", {
  ox <- data.frame(
    id = 1,
    cho_total = 2.0,
    fat_total = 0.5,
    protein_ox = 0.1
  )

  energy <- calc_energy_yield(ox, cho_factor = 4.0, fat_factor = 9.0, protein_factor = 4.0)

  expect_equal(energy$e_cho_total, 2.0 * 4.0)
  expect_equal(energy$e_fat, 0.5 * 9.0)
  expect_equal(energy$e_protein, 0.1 * 4.0)
})

test_that("calc_energy_percent calculates correctly", {
  ox <- data.frame(
    id = 1,
    cho_total = 2.0,
    fat_total = 0.5,
    protein_ox = 0.1
  )

  energy <- calc_energy_yield(ox)
  pct <- calc_energy_percent(energy)

  # Check percentage columns
  expect_true("pct_cho_total" %in% names(pct))
  expect_true("pct_fat" %in% names(pct))
  expect_true("pct_protein" %in% names(pct))

  # Percentages should sum to 100 (within rounding)
  total_pct <- pct$pct_cho_total + pct$pct_fat + pct$pct_protein
  expect_equal(total_pct, 100, tolerance = 0.1)
})

test_that("calc_total_energy uses Weir equation correctly", {
  vo2 <- 2.5  # L/min
  vco2 <- 2.3  # L/min

  # Weir: EE = 3.941 * VO2 + 1.106 * VCO2
  expected <- 3.941 * vo2 + 1.106 * vco2
  result <- calc_total_energy(vo2, vco2, method = "weir")

  expect_equal(result, expected)
})

test_that("calc_total_energy uses Brockway equation correctly", {
  vo2 <- 2.5
  vco2 <- 2.3

  # Brockway: EE = 3.869 * VO2 + 1.195 * VCO2
  expected <- 3.869 * vo2 + 1.195 * vco2
  result <- calc_total_energy(vo2, vco2, method = "brockway")

  expect_equal(result, expected)
})

test_that("summarize_energy works by group", {
  energy <- data.frame(
    protocol = c("A", "A", "B", "B"),
    pct_cho_total = c(60, 62, 55, 57),
    pct_fat = c(35, 33, 40, 38),
    e_total = c(10, 11, 9, 10)
  )

  # No id column: rows are the unit, with a message
  expect_message(
    summary <- summarize_energy(energy, by = "protocol"),
    "row"
  )

  expect_equal(nrow(summary), 2)  # Two protocols
  expect_equal(summary$n, c(2, 2))
  expect_true("pct_cho_total_mean" %in% names(summary))
  expect_true("pct_cho_total_sd" %in% names(summary))
  expect_true("pct_cho_total_se" %in% names(summary))
  expect_true("pct_cho_total_ci_low" %in% names(summary))
  expect_true("e_total_ci_high" %in% names(summary))
})

test_that("summarize_energy averages each subject first", {
  energy <- data.frame(
    id = c(1, 1, 1, 2),
    pct_cho_total = c(60, 62, 64, 50),
    e_total = c(10, 11, 12, 9)
  )

  summary <- summarize_energy(energy)

  expect_equal(summary$n, 2)
  expect_equal(summary$pct_cho_total_mean, mean(c(62, 50)))
  expect_equal(summary$e_total_sd, sd(c(11, 9)))
})

# Energy table of analyze_oxidation() with one missing gas value in row 1
energy_with_missing <- function(study, col) {
  calo <- study@calorimetry
  calo@data[[S7::prop(calo, paste0(col, "_col"))]][1] <- NA
  study@calorimetry <- calo
  suppressMessages(analyze_oxidation(study))@energy_contributions
}

test_that("a missing VO2 or VCO2 gives NA total energy and percentages", {
  full_study <- example_study()
  # Without urea data there is no protein oxidation
  gas_study <- full_study
  gas_study@urea <- NULL

  for (study in list(gas_study, full_study)) {
    complete <- suppressMessages(analyze_oxidation(study))@energy_contributions
    pct <- grep("^pct_", names(complete), value = TRUE)
    expect_false(anyNA(complete$e_total))

    for (col in c("vo2", "vco2")) {
      energy <- energy_with_missing(study, col)
      expect_true(is.na(energy$e_total[1]))
      expect_true(all(is.na(energy[1, pct])))
      expect_equal(is.na(energy$e_total[-1]), rep(FALSE, nrow(energy) - 1))
    }
  }
  # The last study has protein: its energy is known, but not its share
  expect_false(anyNA(energy$e_protein))
})

test_that("a row with missing gas values does not enter the energy means", {
  ox <- data.frame(id = 1:3, cho_total = c(NA, 2, 2.5), fat_total = c(NA, 0.5, 0.4),
                   protein_ox = 0.1)
  energy <- calc_energy_percent(calc_energy_yield(ox))

  s <- summarize_oxidation(energy, vars = c("e_total", "pct_protein"))
  expect_equal(s$e_total_mean, mean(energy$e_total[2:3]))
  expect_equal(s$pct_protein_mean, mean(energy$pct_protein[2:3]))
})

test_that("e_total is the sum of CHO and fat when only protein is missing", {
  ox <- data.frame(id = 1:2, cho_total = 2, fat_total = 0.5, protein_ox = c(NA, 0.1))
  energy <- calc_energy_percent(calc_energy_yield(ox))

  expect_equal(energy$e_total, 2 * 3.72 + 0.5 * 9.44 + c(0, 0.1 * 4.70))
  expect_equal(energy$pct_cho_total[1] + energy$pct_fat[1], 100)
  expect_true(is.na(energy$pct_protein[1]))

  # No protein column at all
  expect_equal(calc_energy_yield(ox[1, 1:3])$e_total, energy$e_total[1])
})
