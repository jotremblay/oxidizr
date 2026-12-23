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

read_lines <- function(lines) {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(lines, path, useBytes = TRUE)
  app$read_table(path, "file.csv")$data
}

test_that("no number is read with a wrong decimal mark", {
  # a comment with a decimal comma in a file with decimal points
  expect_equal(read_lines(c("id;time;vo2;note", "1;30;2.414;1,5 L", "1;60;2.5;1,5", "1;90;2.6;"))$vo2, c(2.414, 2.5, 2.6))
  # the first decimal comma far down the file
  expect_equal(utils::tail(read_lines(c("id;time;vo2", rep("1;30;2", 60), "1;60;2,45"))$vo2, 1), 2.45)
  # quoted decimal commas between commas
  expect_equal(read_lines(c("id,time,vo2,rexp", '1,30,"2,414","-24,03"'))$vo2, 2.414)
  # "2,414" alone can be 2.414 or 2414, and a file can mix both marks: not read as numbers
  for (lines in list(c("id,time,vo2,vco2", '1,30,"2,414","2,204"'), c("id;time;vo2;vco2", "1;30;2,41;2", "1;60;2.5;2"))) {
    d <- read_lines(lines)
    expect_match(app$check_columns(d, app$guess_columns(names(d)))[1], "must hold numbers.*for example")
  }
})

test_that("empty lines, UTF-16 and late values are read or explained", {
  expect_equal(read_lines(c("", "id;time;vo2", "1;30;2,4"))$vo2, 2.4)
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  writeBin(c(as.raw(c(0xff, 0xfe)), iconv("id\ttime\n", "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]]), path)
  expect_error(app$read_table(path, "f.txt"), "UTF-16")

  # an Excel column that starts after row 1000 holds numbers
  skip_if_not_installed("writexl")
  book <- tempfile(fileext = ".xlsx")
  on.exit(unlink(book), add = TRUE)
  writexl::write_xlsx(data.frame(id = 1:1200, rpla = c(rep(NA, 1100), rep(-20.5, 100))), book)
  expect_equal(app$read_table(book, "f.xlsx")$data$rpla[1200], -20.5)
})

test_that("rows without a protocol are left out, and empty columns are named", {
  d <- app$read_table(study_path, "s.csv")$data
  cols <- app$guess_columns(names(d))
  d$protocol[5] <- NA
  kept <- app$run_code(app$data_code(as.list(cols)), d)$data
  expect_equal(nrow(kept), nrow(d) - 1)
  expect_setequal(kept$protocol, c("Water", "Glucose"))
  d$protocol <- NA
  expect_match(app$check_columns(d, cols), "has no values", all = FALSE)
})

test_that("a file that is not UTF-8 keeps its accents", {
  d <- read_lines(iconv(c("Sujet;Condition exp\u00e9rimentale;VO2", "1;T\u00e9moin;2,5"), "UTF-8", "latin1"))
  expect_equal(names(d)[2], "Condition exp\u00e9rimentale")
  expect_equal(d[[2]], "T\u00e9moin")
  expect_equal(d$VO2, 2.5)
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

test_that("the bars are complete when plasma values are missing", {
  d <- app$read_table(study_path, "s.csv")$data
  fructose <- transform(d[d$protocol == "Glucose", ], protocol = "Fructose", rpla = NA)
  d$rpla[d$protocol == "Glucose" & d$id <= 3] <- NA
  all_trials <- rbind(d, fructose)
  s <- example_settings(d, rexo = c(Glucose = -11, Fructose = -11))
  values <- app$values_table(run_example(s, all_trials)$results, "Water")
  bars <- ggplot2::layer_data(app$plot_energy(values), 1)
  expect_equal(as.numeric(tapply(bars$xmax, bars$y, max)), c(100, 100, 100))
  expect_match(app$energy_note(values), "for Glucose, because")
  expect_equal(app$cho_parts(values), c("cho_exo", "cho_endo", "cho_liv", "cho_mus"))
  long <- app$rates_long(values, app$rates_vars(values, "sources"))
  expect_setequal(long$series[long$protocol == "Glucose"], c("cho_total", "cho_exo", "cho_liv", "cho_mus"))
  expect_setequal(long$series[long$protocol == "Fructose"], c("cho_total", "cho_exo", "cho_endo"))
  # endogenous is shown for a subject without plasma values, and at all times when some have none
  one <- \(id) app$rates_long(values, app$rates_vars(values, "sources"), subject = id)
  expect_setequal(one("2")$series[one("2")$protocol == "Glucose"], c("cho_total", "cho_exo", "cho_endo"))
  expect_setequal(one("5")$series[one("5")$protocol == "Glucose"], c("cho_total", "cho_exo", "cho_liv", "cho_mus"))
  late <- app$rates_long(transform(values, cho_liv = ifelse(time > 60, NA, cho_liv), cho_mus = ifelse(time > 60, NA, cho_mus)),
                         app$rates_vars(values, "sources"))
  expect_equal(late$time[late$series == "cho_endo" & late$protocol == "Glucose"], c(30, 60, 90, 120))
  # every line has its name right of the last time, also liver and muscle, which end at 60 min
  plot <- app$plot_rates(late)
  names_drawn <- subset(ggplot2::layer_data(plot, length(plot$layers)), PANEL == 2)
  expect_setequal(trimws(names_drawn$label), c("Total CHO", "Exogenous", "Endogenous", "Liver", "Muscle"))
  expect_equal(unique(names_drawn$x), 120)
  # a mean over some of the times is marked
  fewer_times <- transform(values, cho_liv = ifelse(time == 30, NA, cho_liv))
  marked <- \(x) lengths(regmatches(as.character(app$summary_ui(x, c(cho_liv = "Liver"))), gregexpr(" \\*", as.character(app$summary_ui(x, c(cho_liv = "Liver"))))))
  expect_equal(marked(values), 0)
  expect_equal(marked(fewer_times), 1)
  stopped_early <- values[!(values$id == 5 & values$protocol == "Glucose" & values$time > 60), ]
  expect_equal(marked(stopped_early), 1)
  # 5 of the 8 subjects have a liver value
  html <- as.character(app$summary_ui(values, c(cho_exo = "Exogenous", cho_liv = "Liver")))
  expect_equal(lengths(regmatches(html, gregexpr("n = 5", html))), 1)
})

test_that("a urea table that does not cover the study is reported", {
  d <- app$read_table(study_path, "s.csv")$data
  urea <- app$read_table(urea_path, "u.csv")$data
  expect_length(app$check_urea(d, urea), 0)
  expect_match(app$check_urea(d, transform(urea, protocol = tolower(protocol)))$problem, "Only in the urea table: water, glucose")
  expect_match(app$check_urea(d, transform(urea, id = paste0("S", id)))$problem, "numbers in one file")
  expect_match(app$check_urea(d, urea[names(urea) != "protocol"])$problem, "no column named .protocol")
  expect_match(app$check_urea(d, urea[urea$id != 2, ])$note, "subject 2 \\(Water\\), subject 2 \\(Glucose\\)\\.")
  expect_match(app$check_urea(d, transform(urea, water_ingested = "1 200"))$problem, "water_ingested.*for example .1 200")
  footnote <- transform(urea[1, ], id = NA, water_ingested = "in mL")
  expect_match(app$check_urea(d, rbind(urea, footnote))$problem, "in mL")
  expect_no_match(app$check_urea(d, transform(urea, protocol = replace(protocol, 3, NA)))$note, "NA")
  # empty rows at the end of the file change nothing
  s <- example_settings(d, urea_names = names(urea))
  s$args$exercise_duration <- 120
  run <- \(u) app$run_code(app$analysis_code(s), app$run_code(app$data_code(s$cols), d)$data, u)$results@oxidation_rates
  expect_equal(run(rbind(urea, NA, NA)), run(urea))
  # every column that the protein calculation needs
  for (column in setdiff(app$urea_columns, "id")) {
    urea_na <- urea
    urea_na[[column]][3] <- NA
    expect_match(app$check_urea(d, urea_na)$note, "subject")
  }
})

test_that("the change with other constants has the sign of the difference", {
  comparison <- data.frame(set = c("Constants in use", "Fat: other"), cho_total_mean = c(2, 1), fat_total_mean = c(-0.10, -0.15))
  html <- as.character(app$constants_ui(comparison, "All data"))
  expect_match(html, "-50.0%.*-50.0%")
})

test_that("long trial names are wrapped, not cut", {
  name <- "Glucose plus fructose ratio 1:0.8_dose_1_with_caffeine"
  wrapped <- app$wrap_name(name, 12)
  expect_true(all(nchar(strsplit(wrapped, "\n")[[1]]) <= 12))
  expect_equal(gsub("[ \n]", "", wrapped), gsub(" ", "", name))
  expect_equal(app$wrap_name(c("Water", "Glucose"), 12), c("Water", "Glucose"))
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
      unit = "L/min", time_range = c(30, 120), control = "Water", rexo_71_108_117_99_111_115_101 = -11, own_background = "group",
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

test_that("settings are kept, and protein problems are explained", {
  urea <- utils::read.csv(urea_path)
  part <- tempfile(fileext = ".csv")
  on.exit(unlink(part))
  utils::write.csv(urea[urea$id != 2, ], part, row.names = FALSE)
  glucose <- "rexo_71_108_117_99_111_115_101"
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    session$setInputs(example = 1)
    guess <- app$guess_columns(names(study_file()$data))
    do.call(session$setInputs, stats::setNames(as.list(guess), paste0("col_", names(guess))))
    session$setInputs(
      col_rexo = "", unit = "L/min", time_range = c(30, 120), control = "Water", own_background = "group",
      error = "sd", rates_show = "all", subject = "", lipid = "diop", molar_volume = "livesey_elia",
      protein = "kleiber", energy = "iom"
    )
    do.call(session$setInputs, stats::setNames(list(-25), glucose))
    session$setInputs(time_range = c(60, 90), own_background = "own")

    # another column match: what the user set stays
    session$setInputs(col_rpla = "")
    expect_match(output$study_controls$html, 'data-from="60" data-to="90"')
    expect_match(output$study_controls$html, 'value="own" checked')
    expect_match(output$rexo_inputs$html, 'value="-25"')

    session$setInputs(urea_file = list(datapath = part, name = "urea.csv"))
    expect_match(output$duration_ui$html, 'value="120"')
    for (duration in c(-60, 0, NA)) {
      session$setInputs(duration = duration)
      expect_match(output$notice$html, "Give an exercise duration above 0 min")
    }
    session$setInputs(duration = 120)
    expect_match(output$notice$html, "No complete urea values for subject 2")
    expect_gt(nrow(values()), 0)
    session$setInputs(subject = "3")
    expect_match(output$subject_note$html, "Subject 3")
  })
})

test_that("a view without values gives a message, not an error", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  d <- utils::read.csv(study_path)
  d$vo2[d$id == 3] <- NA
  d[d$id == 4, c("vo2", "vco2", "rexp", "rpla")] <- NA
  d <- d[d$id != 5 | d$time == 30, ]
  d$time[d$id == 5] <- 5
  utils::write.csv(d, path, row.names = FALSE, na = "")
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    session$setInputs(file = list(datapath = path, name = "study.csv"))
    guess <- app$guess_columns(names(study_file()$data))
    do.call(session$setInputs, stats::setNames(as.list(guess), paste0("col_", names(guess))))
    session$setInputs(rexo_71_108_117_99_111_115_101 = -11, unit = "L/min", control = "Water",
                      time_range = c(30, 120), own_background = "group", error = "sd")
    for (one in c("3", "4", "5")) {
      session$setInputs(subject = one)
      expect_equal(nrow(long()), 0)
      expect_match(output$rates_plot$alt, "No values to show here")
      expect_match(output$rates_table$html, if (one == "3") "Exogenous" else "No values to show here")
      expect_gt(file.size(output$export_pdf), 1000)
    }
    # without VO2, the other view still shows the exogenous and liver rates
    session$setInputs(subject = "3", rates_show = "sources")
    expect_match(output$rates_plot$alt, "for Exogenous, Liver by protocol")
  })
})

test_that("the warning about the first 30 min is shown", {
  d <- app$read_table(study_path, "s.csv")$data
  d$time <- d$time - 30
  s <- example_settings(d)
  s$args$time_range <- c(0, 90)
  expect_match(run_example(s, d)$warnings, "before 30 min", all = FALSE)
})

test_that("a typed value is kept even when the app proposed it before", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  d <- utils::read.csv(study_path)
  utils::write.csv(transform(d, other = rexo - 14), path, row.names = FALSE, na = "")
  shiny::testServer(shiny::shinyAppDir(app_dir), {
    glucose <- "rexo_71_108_117_99_111_115_101"
    shown <- \() as.numeric(sub('.*value="([^"]*)".*', "\\1", output$rexo_inputs$html))
    type <- \(x) do.call(session$setInputs, stats::setNames(list(x), glucose))
    session$setInputs(file = list(datapath = path, name = "study.csv"))
    guess <- app$guess_columns(names(study_file()$data))
    do.call(session$setInputs, stats::setNames(as.list(guess), paste0("col_", names(guess))))
    session$setInputs(unit = "L/min", control = "Water", time_range = c(30, 120), own_background = "group")
    expect_equal(shown(), -11)
    type(-11) # the browser returns the proposal
    # another column: its value replaces the proposal, also when a second change comes before the browser answers
    session$setInputs(col_rexo = "other")
    expect_equal(shown(), -25)
    session$setInputs(col_rpla = "")
    expect_equal(shown(), -25)
    type(-25)
    # the user types the first proposal
    type(-11)
    session$setInputs(col_rpla = "rpla")
    expect_equal(shown(), -11)
  })
})
