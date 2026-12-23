# Simulated crossover study for the app and the examples (not real data).
# 8 subjects, a water and a glucose trial, 4 time points. The glucose is from
# maize (-11 per mil), the background about -24.5 per mil.
library(oxidizr)
set.seed(12)
k <- stoich_coefficients$co2_cho_ratio
n <- 8
times <- c(30, 60, 90, 120)
subject <- data.frame(
  id = seq_len(n),
  vo2 = rnorm(n, 2.8, 0.25),
  rer = rnorm(n, 0, 0.012),
  ref = rnorm(n, -24.5, 0.45),
  exo = rnorm(n, 1, 0.12)
)

d <- expand.grid(time = times, protocol = c("Water", "Glucose"), id = seq_len(n),
                 stringsAsFactors = FALSE)
s <- subject[d$id, ]
i <- match(d$time, times)
glucose <- d$protocol == "Glucose"
rer <- ifelse(glucose, c(0.925, 0.915, 0.905, 0.900)[i], c(0.905, 0.890, 0.875, 0.865)[i])
d$vo2 <- s$vo2 * c(1, 1.01, 1.02, 1.03)[i] + rnorm(nrow(d), 0, 0.03)
d$vco2 <- d$vo2 * (rer + s$rer + rnorm(nrow(d), 0, 0.005))
ref <- s$ref + c(0.1, 0.2, 0.3, 0.35)[i] + rnorm(nrow(d), 0, 0.1)
exo <- c(0.35, 0.65, 0.82, 0.90)[i] * s$exo                # g/min
d$rexp <- ifelse(glucose, ref + exo * k / d$vco2 * (-11 - ref), ref)
d$rpla <- ifelse(glucose, ref + c(0.45, 0.65, 0.75, 0.78)[i] * (-11 - ref) + rnorm(nrow(d), 0, 0.2), NA)
d$rexo <- ifelse(glucose, -11, NA)
d <- d[c("id", "protocol", "time", "vo2", "vco2", "rexp", "rpla", "rexo")]
d[c("vo2", "vco2")] <- round(d[c("vo2", "vco2")], 3)
d[c("rexp", "rpla")] <- round(d[c("rexp", "rpla")], 2)
write.csv(d, "inst/extdata/example_study.csv", row.names = FALSE, na = "")

mass <- round(rnorm(n, 72, 6), 1)
b <- expand.grid(protocol = c("Water", "Glucose"), id = seq_len(n), stringsAsFactors = FALSE)
b$initial_body_mass <- mass[b$id] + round(rnorm(2 * n, 0, 0.3), 1)
b$final_body_mass <- b$initial_body_mass - round(rnorm(2 * n, 0.7, 0.2), 1)
b$water_ingested <- 1200
b$urine_vol <- round(rnorm(2 * n, 230, 40))
b$sweat_urea <- round(rnorm(2 * n, 9, 1.5), 1)
b$urine_urea <- round(rnorm(2 * n, 240, 35))
b$temperature <- 21
b$humidity <- 45
b$pressure <- 755
write.csv(b[c("id", setdiff(names(b), "id"))], "inst/extdata/example_urea.csv", row.names = FALSE)
