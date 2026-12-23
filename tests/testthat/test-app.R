skip_if_not_installed("shiny")
skip_if_not_installed("bslib")

app_dir <- system.file("app", package = "oxidizr")
app <- new.env(parent = asNamespace("oxidizr"))
for (file in c("analysis.R", "display.R")) sys.source(file.path(app_dir, "R", file), app)

study_path <- system.file("extdata", "example_study.csv", package = "oxidizr")
urea_path <- system.file("extdata", "example_urea.csv", package = "oxidizr")

example_settings <- function(data, ...) {
  utils::modifyList(list(
    cols = as.list(app$guess_columns(names(data))), unit = "L/min", rexo = c(Glucose = -11),
    args = list(time_range = c(30, 120), control_protocol = "Water"), urea_names = NULL,
    uncertainty = list(vo2 = 0.01),
    constants = list(lipid = "diop", molar_volume = "livesey_elia", protein = "kleiber", energy = "iom")
  ), list(...))
}
run_example <- function(settings, data, urea = NULL) {
  data <- app$run_code(app$data_code(settings$cols), data)$data
  app$run_code(app$analysis_code(settings), data, urea)
}

test_that("files with French settings are read as numbers and matched", {
  d <- utils::read.csv(study_path)
  names(d) <- c("Sujet", "Essai", "Temps (min)", "VO2 (L/min)", "VCO2 (L/min)", "d13C-CO2", "d13C-plasma", "d13C-exo")
  french <- tempfile(fileext = ".csv")
  on.exit(unlink(french))
  utils::write.csv2(d, french, row.names = FALSE, na = "")
  read <- app$read_table(french, "french.csv")$data
  expect_equal(read[["VO2 (L/min)"]], d[["VO2 (L/min)"]])
  expect_equal(app$guess_columns(names(read)),
               c(id = "Sujet", time = "Temps (min)", vo2 = "VO2 (L/min)", vco2 = "VCO2 (L/min)",
                 protocol = "Essai", rexp = "d13C-CO2", rexo = "d13C-exo", rpla = "d13C-plasma"))

  # ";" between columns with "." in the numbers
  utils::write.table(d, french, sep = ";", dec = ".", row.names = FALSE, na = "")
  expect_equal(app$read_table(french, "french.csv")$data[["VO2 (L/min)"]], d[["VO2 (L/min)"]])
})

test_that("column problems are named", {
  d <- data.frame(id = 1, time = 30, vo2 = "n/d", vco2 = 2)
  cols <- app$guess_columns(names(d))
  expect_match(app$check_columns(d, cols[-1]), "Subject")
  expect_match(app$check_columns(d, cols), "VO\u2082 must hold numbers")
  d$vo2 <- 2
  expect_length(app$check_columns(d, cols), 0)
  cols["vco2"] <- "vo2"
  expect_match(app$check_columns(d, cols), "used twice")
})

test_that("the exported script gives the results of the app", {
  study <- app$read_table(study_path, "s.csv", quote(system.file("extdata", "example_study.csv", package = "oxidizr")))
  urea <- app$read_table(urea_path, "u.csv", quote(system.file("extdata", "example_urea.csv", package = "oxidizr")))
  s <- example_settings(study$data, urea_names = names(urea$data))
  s$args$exercise_duration <- 120
  in_app <- run_example(s, study$data, urea$data)$results

  script <- app$script_text(c(
    rlang::expr(data <- !!study$read), rlang::expr(urea <- as.data.frame(!!urea$read)),
    app$data_code(s$cols), app$analysis_code(s)
  ))
  env <- new.env(parent = globalenv())
  suppressMessages(suppressWarnings(eval(parse(text = script), env)))
  expect_equal(env$results@energy_contributions, in_app@energy_contributions)
  expect_true(any(is.finite(in_app@energy_contributions$cho_liv)))
  expect_gt(min(in_app@energy_contributions$protein_ox), 0)
})

test_that("a file without protocol, 13C or urea is analyzed", {
  d <- utils::read.csv(study_path)
  d <- d[d$protocol == "Water", c("id", "time", "vo2", "vco2")]
  s <- example_settings(d, rexo = numeric())
  s$args <- list(time_range = c(30, 120))
  values <- app$values_table(run_example(s, d)$results)
  expect_equal(nrow(values), 32)
  expect_null(app$cho_parts(values))
  expect_s3_class(app$plot_energy(values), "ggplot")
})

test_that("energy shares add up to 100% in each trial", {
  d <- app$read_table(study_path, "s.csv")$data
  values <- app$values_table(run_example(example_settings(d), d)$results, "Water")
  shares <- ggplot2::layer_data(app$plot_energy(values), 1)
  expect_equal(as.numeric(tapply(shares$xmax - shares$xmin, shares$y, sum)), c(100, 100))
})

test_that("a negative share is drawn left of 0 and the totals stay right of the bars", {
  d <- app$read_table(study_path, "s.csv")$data
  glucose <- d$protocol == "Glucose"
  d$vco2[glucose] <- 1.04 * d$vo2[glucose] # RER above 1: negative fat
  p <- app$plot_energy(app$values_table(run_example(example_settings(d), d)$results, "Water"))
  bars <- ggplot2::layer_data(p, 1)
  expect_equal(bars$xmax[bars$xmin < 0], 0)
  expect_equal(as.numeric(tapply(bars$xmax, bars$y, max) + tapply(bars$xmin, bars$y, min)), c(100, 100))
  expect_true("-13%" %in% ggplot2::layer_data(p, 2)$label)
  expect_gt(min(ggplot2::layer_data(p, 3)$x), max(bars$xmax))
})

test_that("the app goes from the example study to results", {
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    session$setInputs(example = 1)
    guess <- app$guess_columns(names(study_file()$data))
    do.call(session$setInputs, stats::setNames(as.list(guess), paste0("col_", names(guess))))
    session$setInputs(
      unit = "L/min", time_range = c(30, 120), control = "Water", rexo_2 = -11, own_background = "group",
      error = "sd", rates_show = "sources", subject = "", lipid = "diop", molar_volume = "livesey_elia",
      protein = "kleiber", energy = "iom"
    )
    expect_null(analysis()$problem)
    expect_equal(shown(), c("cho_total", "cho_exo", "cho_liv", "cho_mus"))
    expect_equal(nrow(values()), 64)
    expect_no_match(output$rates_table$html, "Protein") # no urea loaded
    expect_gt(file.size(output$export_xlsx), 0)
    expect_gt(file.size(output$export_pdf), 0)
    session$setInputs(col_vo2 = "")
    expect_match(output$notice$html, "Choose the column for: VO\u2082")
  })
})
