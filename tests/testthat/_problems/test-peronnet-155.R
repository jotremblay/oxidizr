# Extracted from test-peronnet.R:155

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "oxidizr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
study <- example_study(n = 4)
res <- suppressMessages(analyze_oxidation(study, control_protocol = "Water", validate = FALSE))
num <- res
rates <- num@oxidation_rates
rates$code <- as.integer(factor(rates$protocol))
num@oxidation_rates <- rates
expect_no_error(ggplot2::ggplot_build(plot_oxidation_timecourse(num, by = "code")))
iso <- study@isotopes
rexp <- iso@rexp
rexp$protocol <- as.integer(factor(rexp$protocol))
expect_no_error(ggplot2::ggplot_build(
    plot_isotope_enrichment(IsotopeData(rexp = rexp), by = "protocol")
  ))
