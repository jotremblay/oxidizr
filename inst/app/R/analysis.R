# From a file to an OxidationResults object. The analysis is built as R calls,
# which the app runs and also exports as a script, so the two cannot differ.

roles <- c(
  id = "Subject", time = "Time (min)", vo2 = "VO\u2082", vco2 = "VCO\u2082",
  protocol = "Protocol", rexp = "Breath \u03b4\u00b9\u00b3C",
  rexo = "Ingested \u03b4\u00b9\u00b3C", rpla = "Plasma glucose \u03b4\u00b9\u00b3C"
)
required <- c("id", "time", "vo2", "vco2")
urea_columns <- c("id", "initial_body_mass", "final_body_mass", "water_ingested", "urine_vol",
                  "sweat_urea", "urine_urea", "temperature", "humidity", "pressure")

# How to read a file: "xlsx", or the delimiter and decimal mark of a text file.
# Files saved with French settings have ";" between columns and "," in numbers.
file_format <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls")) return("xlsx")
  if (!ext %in% c("csv", "tsv", "txt")) stop("The file must be .csv, .tsv, .txt, .xlsx or .xls.")
  lines <- readLines(path, n = 50, warn = FALSE)
  counts <- vapply(c(",", ";", "\t"), \(d) lengths(regmatches(lines[1], gregexpr(d, lines[1], fixed = TRUE))), 1L)
  delim <- names(counts)[which.max(counts)]
  decimal <- if (delim != "," && any(grepl("[0-9],[0-9]", lines[-1]))) "," else "."
  list(delim = delim, decimal = decimal)
}

read_call <- function(path, format) {
  if (identical(format, "xlsx")) return(rlang::expr(readxl::read_excel(!!path)))
  if (format$delim == ",") return(rlang::expr(readr::read_csv(!!path, show_col_types = FALSE)))
  rlang::expr(readr::read_delim(!!path, delim = !!format$delim, trim_ws = TRUE,
                                locale = readr::locale(decimal_mark = !!format$decimal), show_col_types = FALSE))
}

# `shown` is the path written in the exported script
read_table <- function(path, name, shown = name) {
  format <- file_format(path, name)
  data <- as.data.frame(eval(read_call(path, format)))
  if (nrow(data) == 0) stop("The file has no rows.")
  list(name = name, data = data, read = read_call(shown, format))
}

guess_columns <- function(names) {
  key <- gsub("[^a-z0-9]", "", tolower(names))
  gas <- "(lmin|mlmin|stpd|mean|moy|moyen)*$"
  patterns <- c(
    id = "^(id|subject|participant|sujet|athlete)(id|no|number)?$",
    time = "^(time|temps|minutes?|min)(min|minutes?)?$",
    vo2 = paste0("^vo2", gas), vco2 = paste0("^vco2", gas),
    protocol = "^(protocol|protocole|condition|trial|treatment|traitement|essai|group|groupe)s?$",
    rexp = "^(rexp|d13cco2|d13cexp|d13cbreath)", rexo = "^(rexo|d13cexo|d13cdrink)", rpla = "^(rpla|d13cpla)"
  )
  found <- vapply(patterns, \(p) names[grep(p, key)[1]], character(1))
  found[!is.na(found)]
}

# What stops the analysis, in words (character(0) when nothing does)
check_columns <- function(data, cols) {
  absent <- setdiff(required, names(cols))
  if (length(absent) > 0) {
    return(paste0("Choose the column for: ", paste(roles[absent], collapse = ", "), "."))
  }
  twice <- unique(cols[duplicated(cols)])
  text <- setdiff(names(cols), c("id", "protocol"))
  text <- text[!vapply(data[cols[text]], \(x) is.numeric(x) || all(is.na(x)), logical(1))]
  c(
    if (length(twice)) paste0("The column \u201c", twice, "\u201d is used twice. Choose another one."),
    if (length(text)) paste0(roles[text], " must hold numbers. The column \u201c", cols[text], "\u201d holds text.")
  )
}

# Rename the columns; leave out rows without a subject or a time
data_code <- function(cols) {
  rlang::exprs(
    data <- dplyr::select(data, !!!cols),
    data <- as.data.frame(tidyr::drop_na(data, id, time)),
    !!!if ("protocol" %in% names(cols)) rlang::exprs(data$protocol <- as.character(data$protocol))
  )
}

# `s`: cols, unit, aggregate, args (of analyze_oxidation), rexo (named by
# protocol; empty for no 13C), urea_names (NULL for no urea), constants, uncertainty
analysis_code <- function(s) {
  keys <- intersect(c("id", "protocol", "time"), names(s$cols))
  protocol <- if ("protocol" %in% keys) "protocol"
  code <- list()
  parts <- list(calorimetry = rlang::expr(CalorimetryData(
    data = data[!!c(keys, "vo2", "vco2")], vo2_unit = !!s$unit, protocol_col = !!protocol
  )))

  if (length(s$rexo) > 0) {
    tracers <- intersect(c("rexp", "rpla"), names(s$cols))
    code <- c(code, rlang::expr(
      enrichment <- dplyr::summarise(
        data, dplyr::across(dplyr::all_of(!!tracers), \(x) mean(x, na.rm = TRUE)),
        .by = dplyr::all_of(!!keys)
      )
    ))
    parts$isotopes <- rlang::expr(IsotopeData(
      rexp = enrichment,
      rexo = data.frame(protocol = !!names(s$rexo), rexo = !!unname(s$rexo)),
      rpla = !!if ("rpla" %in% tracers) {
        rlang::expr(enrichment[enrichment$protocol %in% !!names(s$rexo), ])
      },
      protocol_col = "protocol"
    ))
  }

  if (!is.null(s$urea_names)) {
    by <- intersect(c("id", protocol), s$urea_names)
    if (!"saline" %in% s$urea_names) code <- c(code, rlang::expr(urea$saline <- 0))
    if ("protocol" %in% by) code <- c(code, rlang::expr(urea$protocol <- as.character(urea$protocol)))
    parts$urea <- rlang::expr(UreaData(data = urea[!!c(by, "sweat_urea", "urine_urea", "urine_vol")]))
    parts$environment <- rlang::expr(
      EnvironmentData(data = urea[!!c(by, "temperature", "humidity", "pressure")])
    )
    parts$subjects <- rlang::expr(SubjectData(
      data = urea[!!c(by, "initial_body_mass", "final_body_mass", "water_ingested", "saline")],
      protocol_col = !!if ("protocol" %in% by) "protocol"
    ))
  }

  c(code, rlang::exprs(
    study <- oxidation_study(!!!parts),
    results <- analyze_oxidation(
      study, !!!s$args,
      constants = oxidation_constants(!!!s$constants),
      uncertainty = oxidation_uncertainty(!!!s$uncertainty)
    )
  ))
}

# Run the calls on the loaded tables; keep the warnings to show them
run_code <- function(code, data, urea = NULL) {
  env <- list2env(list(data = data, urea = urea), parent = globalenv())
  warnings <- character()
  withCallingHandlers(
    for (call in code) eval(call, env),
    message = \(m) invokeRestart("muffleMessage"),
    warning = \(w) {
      warnings <<- c(warnings, cli::ansi_strip(conditionMessage(w)))
      invokeRestart("muffleWarning")
    }
  )
  c(as.list(env), list(warnings = unique(warnings)))
}

# A call as text, one argument per line when it is long
format_call <- function(x, indent = "") {
  one <- paste(deparse(x, width.cutoff = 500L), collapse = " ")
  if (!is.call(x) || nchar(indent) + nchar(one) <= 88) return(one)
  if (identical(x[[1]], quote(`<-`))) return(paste(deparse(x[[2]]), "<-", format_call(x[[3]], indent)))
  name <- deparse(x[[1]])
  if (!grepl("^[A-Za-z_.:]+$", name) || name == "function") return(one)
  inner <- paste0(indent, "  ")
  args <- as.list(x)[-1]
  labels <- if (is.null(names(args))) "" else ifelse(nzchar(names(args)), paste(names(args), "= "), "")
  args <- paste0(inner, labels, vapply(args, format_call, "", indent = inner), collapse = ",\n")
  paste0(name, "(\n", args, "\n", indent, ")")
}

script_text <- function(code) {
  lines <- vapply(code, format_call, character(1))
  c(paste0("# Written by the oxidizr app (oxidizr ", utils::packageVersion("oxidizr"), ", ", Sys.Date(), ")"),
    "library(oxidizr)", "", lines)
}

# The chosen constants, then each other option of each part, one at a time.
# The energy values are left out: they do not change the rates in g/min.
constant_sets <- function(chosen) {
  choices <- oxidizr:::constant_options
  parts <- c(lipid = "Fat", molar_volume = "Molar volume", protein = "Protein")
  sets <- list("Constants in use" = do.call(oxidation_constants, chosen))
  for (part in names(parts)) {
    for (option in setdiff(names(choices[[part]]), chosen[[part]])) {
      sets[[paste0(parts[[part]], ": ", choices[[part]][[option]]$label)]] <-
        suppressWarnings(do.call(oxidation_constants, utils::modifyList(chosen, stats::setNames(list(option), part))))
    }
  }
  sets
}
