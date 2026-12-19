# Tests against values published by Péronnet and co-authors

test_that("the Péronnet constant set reproduces the published equations", {
  k <- oxidation_constants(lipid = "fatty_acid", molar_volume = "real_gas",
                           protein = "livesey_elia", energy = "peronnet_massicotte")
  # Péronnet et al. (1998), Eq. 1 and 2: 4.5850 VCO2 - 3.2255 VO2 and
  # 1.6946 VO2 - 1.7012 VCO2, computed from per-gram volumes rounded to 4 decimals
  expect_equal(c(k$cho_vco2, k$cho_vo2, k$fat_vo2, k$fat_vco2),
               c(4.5850, -3.2255, 1.6946, -1.7012), tolerance = 5e-4)
  # k = 0.7426 L CO2 per g glucose; protein 1.010 and 0.843 L/g, 2.9 g per g urea
  expect_equal(k$co2_cho_ratio, 0.7426, tolerance = 1e-4)
  expect_equal(c(k$protein_vo2, k$protein_vco2), c(1.010, 0.843), tolerance = 1e-3)
  expect_equal(k$protein_urea, 2.9, tolerance = 1e-2)
  expect_equal(c(k$energy$cho, k$energy$fat), c(3.8683, 9.7460))
})

test_that("calc_exogenous_cho_dual reproduces Péronnet et al. (1990), p. 1049", {
  res <- calc_exogenous_cho_dual(vco2 = 148.9, rexp_1 = 1.09818, rexp_2 = 1.10086,
                                 rexo_1 = 1.09561, rexo_2 = 1.11482, co2_cho_ratio = 0.743)
  expect_equal(res$cho_exo, 27.96, tolerance = 1e-3)
  expect_equal(res$rendo, 1.09860, tolerance = 1e-5)
  expect_error(calc_exogenous_cho_dual(1, 1, 2, 3, 3), "differ")
  expect_error(calc_exogenous_cho_dual("a", 1, 2, 3, 4), "numeric")
})

test_that("the two-enrichment method recovers a known oxidation with a shifted background", {
  k <- 0.7426
  vco2 <- 2.5
  x <- 0.8                                   # g/min oxidized
  rendo <- 1.0885                            # unknown to the single-trial equation
  rexo <- c(1.0992, 1.1140)
  rexp <- ((vco2 - x * k) * rendo + x * k * rexo) / vco2
  res <- calc_exogenous_cho_dual(vco2, rexp[1], rexp[2], rexo[1], rexo[2], k)
  expect_equal(res$cho_exo, x)
  expect_equal(res$rendo, rendo)
})

test_that("delta and atom percent convert as in Péronnet et al. (1993)", {
  expect_equal(delta_to_atom_percent(c(291.9, -21.05)), c(1.43096, 1.08810), tolerance = 1e-5)
  expect_equal(atom_percent_to_delta(delta_to_atom_percent(c(-25, 0, 50, 400))),
               c(-25, 0, 50, 400))
  expect_equal(delta_to_atom_percent(0), 100 * 0.0112372 / 1.0112372)
})

test_that("delta values and atom percent give close exogenous oxidation", {
  ratio <- function(f) (f(-7) - f(-24)) / (f(50) - f(-24))
  expect_equal(ratio(identity), ratio(delta_to_atom_percent), tolerance = 1e-3)
})

test_that("example_study is reproducible and keeps the random number stream", {
  set.seed(42)
  expected <- stats::runif(1)
  set.seed(42)
  s1 <- example_study()
  expect_identical(stats::runif(1), expected)
  expect_identical(example_study()@calorimetry@data, s1@calorimetry@data)
  expect_true(S7::S7_inherits(s1, OxidationStudy))
  expect_error(example_study(n = 1), "at least 2")
})

test_that("the partition of the example study follows Péronnet et al. (1998)", {
  study <- example_study()
  res <- suppressMessages(analyze_oxidation(study, control_protocol = "Water",
                                            validate = FALSE, uncertainty = NULL))
  ox <- res@oxidation_rates
  glu <- ox[ox$protocol == "Glucose", ]
  expect_equal(glu$cho_endo, glu$cho_total - glu$cho_exo)
  expect_equal(glu$cho_mus, glu$cho_total - glu$cho_pla)
  expect_equal(glu$cho_liv, glu$cho_pla - glu$cho_exo)
  expect_true(all(glu$cho_exo > 0 & glu$cho_pla > glu$cho_exo))
  # Percent contributions sum to 100 with protein in the denominator
  en <- res@energy_contributions
  expect_equal(en$pct_cho_total + en$pct_fat + en$pct_protein, rep(100, nrow(en)))
})

test_that("analyze_oxidation uses the stored reference without a control protocol", {
  study <- example_study()
  expect_no_warning(
    res <- suppressMessages(analyze_oxidation(study, validate = FALSE, uncertainty = NULL))
  )
  ox <- res@oxidation_rates
  glu <- ox[ox$protocol == "Glucose", ]
  # Each row uses the rest value of its own subject and trial
  iso <- study@isotopes
  ref <- iso@rref$rref[match(paste(glu$id, glu$protocol), paste(iso@rref$id, iso@rref$protocol))]
  rexp <- iso@rexp$rexp[match(paste(glu$id, glu$protocol, glu$time),
                              paste(iso@rexp$id, iso@rexp$protocol, iso@rexp$time))]
  expect_equal(glu$cho_exo,
               glu$vco2_lmin * (rexp - ref) / (50 - ref) / stoich_coefficients$co2_cho_ratio)
  # The background rises by 0.3 per mil during exercise: a rest reference
  # gives a higher value than the exercise control trial
  ctrl <- suppressMessages(analyze_oxidation(study, control_protocol = "Water",
                                             validate = FALSE, uncertainty = NULL))
  expect_gt(mean(glu$cho_exo), mean(ctrl@oxidation_rates$cho_exo, na.rm = TRUE))

  # A stated Rref uncertainty propagates, as a random error
  unc <- suppressMessages(analyze_oxidation(
    study, validate = FALSE, uncertainty = oxidation_uncertainty(rref = 0.2, rexp = 0.1)
  ))
  budget <- uncertainty_budget(unc, "cho_exo")
  expect_setequal(budget$source, c("rref", "rexp"))
  expect_true(all(budget$kind == "random"))

  # No reference at all: the 13C calculations are skipped with a warning
  study@isotopes@rref <- data.frame()
  expect_warning(
    res <- suppressMessages(analyze_oxidation(study, validate = FALSE, uncertainty = NULL)),
    "skipping isotope"
  )
  expect_false("cho_exo" %in% names(res@oxidation_rates))
})

test_that("co2_recovery scales the 13C rates only", {
  study <- example_study()
  run <- function(...) suppressMessages(analyze_oxidation(
    study, control_protocol = "Water", validate = FALSE, uncertainty = NULL, ...
  ))@oxidation_rates
  a <- run()
  b <- run(co2_recovery = 0.8)
  ok <- !is.na(a$cho_exo)
  expect_equal(b$cho_exo[ok], a$cho_exo[ok] / 0.8)
  expect_equal(b$cho_pla[ok], a$cho_pla[ok] / 0.8)
  expect_equal(b$cho_total, a$cho_total)
})

test_that("analyze_oxidation reports time points before the equilibration delay", {
  study <- example_study()
  expect_message(
    analyze_oxidation(study, control_protocol = "Water", validate = FALSE,
                      uncertainty = NULL, equilibration = 40),
    "before 40 min"
  )
  msgs <- testthat::capture_messages(
    analyze_oxidation(study, control_protocol = "Water", validate = FALSE,
                      uncertainty = NULL, equilibration = NULL)
  )
  expect_false(any(grepl("equilibrated", msgs)))
})

test_that("plots accept a numeric grouping variable and negative contributions", {
  study <- example_study(n = 4)
  res <- suppressMessages(analyze_oxidation(study, control_protocol = "Water", validate = FALSE))

  num <- res
  rates <- num@oxidation_rates
  rates$code <- as.integer(factor(rates$protocol))
  num@oxidation_rates <- rates
  expect_no_error(ggplot2::ggplot_build(plot_oxidation_timecourse(num, by = "code")))

  rexp <- study@isotopes@rexp
  rexp$protocol <- as.integer(factor(rexp$protocol))
  expect_no_error(ggplot2::ggplot_build(plot_isotope_enrichment(rexp, by = "protocol")))

  # A negative mean contribution is stacked below zero; its error bar ends at
  # the bottom of that segment
  neg <- res
  e <- neg@energy_contributions
  e$pct_protein <- -2
  neg@energy_contributions <- e
  built <- ggplot2::ggplot_build(plot_energy_contribution(neg))
  bars <- built$data[[1]]
  err <- built$data[[2]]
  expect_equal(min(bars$ymin), -2)
  expect_true(all(sort(round(err$ymax, 6)) %in% round(c(bars$ymax, bars$ymin), 6)))
  expect_equal(min(err$ymax), -2)
})
