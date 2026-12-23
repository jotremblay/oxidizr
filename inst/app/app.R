library(shiny)
library(bslib)
library(oxidizr)

constant_choices <- oxidizr:::constant_options

# The lab's text font in the figures too, when R can load it
text_font <- ""
if (requireNamespace("ragg", quietly = TRUE) && requireNamespace("systemfonts", quietly = TRUE)) {
  text_font <- "oxidizr app text"
  if (!text_font %in% systemfonts::registry_fonts()$family) {
    systemfonts::register_font(text_font, plain = normalizePath("www/fonts/Roboto-Regular.ttf"),
                               bold = normalizePath("www/fonts/Roboto-Bold.ttf"))
  }
}

# Colors and fonts of the lab (LPEBA) website
theme <- bs_theme(
  version = 5, preset = "bootstrap",
  bg = "#fcfaf5", fg = "#090909", primary = "#090909", danger = "#9e3b28",
  base_font = "Roboto, 'Helvetica Neue', Arial, sans-serif",
  heading_font = "'Instrument Serif', Georgia, serif",
  "font-size-base" = "0.9375rem", "border-radius" = 0, "border-radius-sm" = 0, "border-radius-lg" = 0,
  "headings-font-weight" = 400, "link-color" = "#090909", "enable-shadows" = FALSE
)

# ---- Interface ----

picker <- function(id, label, choices, selected = NULL) {
  selectInput(id, label, choices, selected, selectize = FALSE, width = "100%")
}
number <- function(id, label, value = NULL, min = NA) {
  numericInput(id, label, value, min = min, step = "any", width = "100%")
}
setup <- function(title, ..., open = FALSE) {
  tags$details(class = "setup", open = if (open) NA, tags$summary(title), div(class = "setup-body", ...))
}
hint <- function(...) p(class = "hint", ...)

example_file <- function(name) system.file("extdata", name, package = "oxidizr")

format_table <- local({
  d <- utils::read.csv(example_file("example_study.csv"), colClasses = "character", na.strings = "NA")
  d <- d[c(1, 2, 5, 6), c("id", "time", "vo2", "vco2", "protocol", "rexp", "rexo", "rpla")]
  div(class = "table-scroll", tags$table(
    class = "format",
    tags$thead(
      tags$tr(tags$th(colspan = 4, "Needed"), tags$th("Several trials"), tags$th(colspan = 3, "With \u00b9\u00b3C")),
      tags$tr(lapply(names(d), \(x) tags$th(scope = "col", x)))
    ),
    tags$tbody(lapply(seq_len(nrow(d)), \(i) tags$tr(lapply(d[i, ], tags$td))))
  ))
})

start_page <- div(
  class = "start",
  div(
    class = "start-open",
    h1("Carbohydrate and fat oxidation from gas exchange"),
    p(class = "lead", HTML("Load VO<sub>2</sub> and VCO<sub>2</sub> for each subject and time point.
      Add breath <sup>13</sup>C to separate ingested carbohydrate from the body\u2019s own.")),
    fileInput("file", "Your data", accept = c(".csv", ".tsv", ".txt", ".xlsx", ".xls"),
              buttonLabel = "Choose a file", placeholder = "or drop a CSV or Excel file", width = "100%"),
    uiOutput("load_error"),
    p("No file at hand? ", actionLink("example", "Open the example study"), " (simulated data).")
  ),
  div(
    class = "start-format",
    h2("One row for each subject and time point"),
    format_table,
    hint("Your column names can differ: you match them after loading. In an Excel file, the first sheet is read."),
    p(downloadLink("template", "Download an example file (CSV)"))
  )
)

constant_picker <- function(part, label) {
  picker(part, label, stats::setNames(names(constant_choices[[part]]), vapply(constant_choices[[part]], \(o) o$label, "")))
}

setup_panel <- sidebar(
  width = 330, class = "setup-panel", open = list(desktop = "open", mobile = "closed"),
  uiOutput("columns"),
  uiOutput("study_controls"),
  setup(
    "Protein from urea",
    uiOutput("urea_state"),
    fileInput("urea_file", "Urea and body mass", accept = c(".csv", ".tsv", ".txt", ".xlsx", ".xls"),
              buttonLabel = "Choose", placeholder = "CSV or Excel", width = "100%"),
    hint("One row for each subject and trial."),
    downloadLink("urea_template", "Download an example table (CSV)"),
    uiOutput("duration_ui")
  ),
  setup(
    "Constants",
    constant_picker("lipid", "Fat"),
    constant_picker("molar_volume", "Molar volume"),
    constant_picker("protein", "Protein"),
    constant_picker("energy", "Energy of CHO, fat and protein")
  ),
  setup(
    "Measurement uncertainty",
    hint("Standard uncertainty of each measurement. Leave a field empty to use only what the data show:
         replicates, and the spread of the control trials."),
    div(class = "pairs",
      number("u_vo2", "VO\u2082 (%)", min = 0), number("u_vco2", "VCO\u2082 (%)", min = 0),
      number("u_volume", "Volume (%)", min = 0), number("u_protein", "Protein (%)", min = 0),
      number("u_rexp", "Breath \u03b4\u00b9\u00b3C (\u2030)", min = 0), number("u_rexo", "Ingested \u03b4\u00b9\u00b3C (\u2030)", min = 0),
      number("u_rpla", "Plasma \u03b4\u00b9\u00b3C (\u2030)", min = 0), number("u_rref", "Background \u03b4\u00b9\u00b3C (\u2030)", min = 0)
    )
  )
)

results_panel <- navset_underline(
  id = "view",
  nav_panel(
    "Rates",
    div(class = "controls", uiOutput("rates_view"), uiOutput("subject_picker"), picker("error", "Statistic", error_names)),
    div(class = "chart",
        plotOutput("rates_plot", height = "auto",
                   hover = hoverOpts("rates_hover", delay = 60, delayType = "throttle", nullOutside = TRUE)),
        uiOutput("rates_tip")),
    uiOutput("subject_note"),
    uiOutput("rates_equations"),
    uiOutput("rates_table")
  ),
  nav_panel(
    "Energy",
    div(class = "chart", plotOutput("energy_plot", height = "auto")),
    uiOutput("energy_equations"),
    uiOutput("energy_table")
  ),
  nav_panel(
    "Uncertainty",
    h2("Which measurement limits the result"),
    hint("Counts the sources stated under \u201cMeasurement uncertainty\u201d and those that the data show."),
    div(class = "controls", uiOutput("budget_picker")),
    uiOutput("budget"),
    h2("How much the constants change the result"),
    hint("Each row changes one constant. The change is relative to the constants in use."),
    uiOutput("constants")
  ),
  nav_panel(span("Data check", textOutput("issue_count", inline = TRUE)), value = "Data check", uiOutput("issues")),
  nav_panel("All values", uiOutput("values"))
)

ui <- page_fillable(
  theme = theme, title = "oxidizr", lang = "en", padding = 0, gap = 0, fillable_mobile = FALSE,
  tags$head(tags$link(rel = "stylesheet", href = "app.css")),
  useBusyIndicators(spinners = FALSE, pulse = TRUE),
  tags$header(
    span(class = "wordmark", "oxidizr"),
    uiOutput("header", class = "header-study")
  ),
  navset_hidden(
    id = "page",
    nav_panel_hidden("start", start_page),
    nav_panel_hidden("work", layout_sidebar(
      sidebar = setup_panel, border = FALSE, fillable = FALSE,
      uiOutput("notice"),
      conditionalPanel("output.ready", results_panel)
    ))
  )
)

# The input for the ingested enrichment of a trial, named after the trial
rexo_id <- function(trial) paste0("rexo_", paste(utf8ToInt(trial), collapse = "_"))

# ---- Server ----

server <- function(input, output, session) {
  study_file <- reactiveVal()
  urea_file <- reactiveVal()
  load_error <- reactiveVal()

  # Inputs are drawn again when the columns change. A value that the user set is
  # kept if it still fits the data; a value that the app proposed is replaced.
  # `sent` holds the proposals that the browser has not returned yet, because the
  # user can change a second column before it does. Another new value is the user's.
  # shortcut: after two redraws within 0.25 s the browser may return neither proposal, and
  # typing the first one is then not seen as the user's. With freezeReactiveValue() the
  # browser does not draw the field again, so mark the user's edits in the browser if it matters.
  by_user <- sent <- list()
  keep <- function(id, default, fits = \(x) TRUE) {
    text <- \(x) paste(if (length(x)) x else NA, collapse = " ")
    if (is.null(by_user[[id]])) {
      by_user[[id]] <<- FALSE
      observeEvent(input[[id]], priority = 1, {
        returned <- match(text(input[[id]]), sent[[id]])
        by_user[[id]] <<- is.na(returned)
        sent[[id]] <<- if (!is.na(returned)) sent[[id]][-seq_len(returned)]
      })
    }
    now <- isolate(input[[id]])
    if (by_user[[id]] && fits(now)) return(now)
    by_user[[id]] <<- FALSE
    sent[[id]] <<- c(sent[[id]], text(default))
    default
  }

  open_study <- function(path, name, shown = name) {
    file <- tryCatch(read_table(path, name, shown), error = identity)
    if (inherits(file, "error")) {
      load_error(paste(name, "could not be read.", conditionMessage(file)))
      return()
    }
    load_error(NULL)
    study_file(file)
    nav_select("page", "work")
  }
  observeEvent(input$file, open_study(input$file$datapath, input$file$name))
  observeEvent(input$example, open_study(
    example_file("example_study.csv"), "example_study.csv",
    shown = quote(system.file("extdata", "example_study.csv", package = "oxidizr"))
  ))
  observeEvent(input$restart, session$reload())
  output$load_error <- renderUI(if (!is.null(load_error())) p(class = "problem", role = "alert", load_error()))

  # Header: which file is open, and the exports
  output$header <- renderUI({
    file <- req(study_file())
    tagList(
      span(class = "file-name", file$name),
      actionLink("restart", "Open another file"),
      div(class = "dropdown",
        tags$button(class = "btn btn-primary dropdown-toggle", type = "button", `data-bs-toggle` = "dropdown", "Export"),
        tags$ul(class = "dropdown-menu dropdown-menu-end",
          tags$li(downloadLink("export_xlsx", "Results (Excel)", class = "dropdown-item")),
          tags$li(downloadLink("export_pdf", "Figures (PDF)", class = "dropdown-item")),
          tags$li(downloadLink("export_r", "R script", class = "dropdown-item"))
        )
      )
    )
  })

  # Settings that depend on the file
  output$columns <- renderUI({
    data <- req(study_file())$data
    guess <- guess_columns(names(data))
    gas <- if ("vo2" %in% names(guess)) data[[guess[["vo2"]]]]
    unit <- if (is.numeric(gas) && isTRUE(stats::median(gas, na.rm = TRUE) > 20)) "mL/min" else "L/min"
    setup("Columns", open = !all(required %in% names(guess)),
      div(class = "pairs", lapply(names(roles), \(role) picker(
        paste0("col_", role), roles[[role]], c("Not in the file" = "", names(data)),
        if (role %in% names(guess)) guess[[role]] else ""
      ))),
      picker("unit", "Unit of VO\u2082 and VCO\u2082", c("L/min", "mL/min"), unit)
    )
  })
  cols <- reactive({
    picked <- lapply(stats::setNames(names(roles), names(roles)), \(role) input[[paste0("col_", role)]])
    req(!any(vapply(picked, is.null, logical(1))))
    unlist(picked[nzchar(picked)])
  })
  problems <- reactive({
    file <- req(study_file())
    req(all(cols() %in% names(file$data)))
    check_columns(file$data, cols())
  })
  data <- reactive({
    req(length(problems()) == 0)
    run_code(data_code(as.list(cols())), study_file()$data)$data
  })
  times <- reactive(sort(unique(data()$time)))
  protocols <- reactive(unique(data()$protocol))
  has_tracer <- reactive(all(c("rexp", "protocol") %in% names(cols())) && length(protocols()) > 1)

  output$study_controls <- renderUI({
    n <- \(x, one) paste(x, if (x == 1) one else paste0(one, "s"))
    lost <- nrow(study_file()$data) - nrow(data())
    control <- grep("^(water|eau|control|contr\u00f4le|placebo|pla|t\u00e9moin)", protocols(), ignore.case = TRUE, value = TRUE)
    tagList(
      div(class = "setup-body",
        p(paste0(n(length(unique(data()$id)), "subject"), ", ",
                 if (length(protocols())) paste0(n(length(protocols()), "protocol"), ", "),
                 n(length(times()), "time point"))),
        if (lost > 0) hint(n(lost, "row"), if (length(protocols())) "without a subject, a time or a protocol left out." else "without a subject or a time left out."),
        if (length(times()) > 1) {
          sliderInput("time_range", "Time used (min)", min(times()), max(times()),
                      keep("time_range", range(times()), \(x) x[1] >= min(times()) && x[2] <= max(times())),
                      step = min(diff(times())), ticks = FALSE, width = "100%")
        }
      ),
      if (has_tracer()) {
        setup("Ingested carbohydrate, from \u00b9\u00b3C", open = TRUE,
          picker("control", "Trial without \u00b9\u00b3C-carbohydrate", c("Choose a trial" = "", protocols()),
                 keep("control", if (length(control)) control[1] else "", \(x) x %in% c("", protocols()))),
          uiOutput("rexo_inputs"),
          radioButtons("own_background", "Background \u03b4\u00b9\u00b3C from",
                       c("the mean of the control trials" = "group", "each subject\u2019s own control trial" = "own"),
                       keep("own_background", "group"))
        )
      }
    )
  })
  tracer_trials <- reactive(setdiff(protocols(), input$control))
  output$rexo_inputs <- renderUI({
    req(input$control)
    lapply(tracer_trials(), \(trial) {
      known <- if ("rexo" %in% names(cols())) mean(data()$rexo[data()$protocol == trial], na.rm = TRUE) else NA
      number(rexo_id(trial), paste0("Ingested \u03b4\u00b9\u00b3C, ", trial, " (\u2030)"),
             keep(rexo_id(trial), if (is.finite(known)) known))
    })
  })
  rexo <- reactive({
    if (!has_tracer()) return(numeric())
    req(!is.null(input$control))
    if (!input$control %in% protocols()) return(numeric())
    values <- lapply(tracer_trials(), \(trial) input[[rexo_id(trial)]])
    req(!any(vapply(values, is.null, logical(1))))
    values <- stats::setNames(as.numeric(unlist(values)), tracer_trials())
    values[!is.na(values)]
  })

  # Urea file
  observeEvent(input$urea_file, {
    file <- tryCatch(read_table(input$urea_file$datapath, input$urea_file$name), error = identity)
    absent <- if (!inherits(file, "error")) setdiff(urea_columns, names(file$data))
    urea_file(if (inherits(file, "error")) {
      list(problem = conditionMessage(file))
    } else if (length(absent)) {
      list(problem = paste0("Missing columns: ", paste(absent, collapse = ", "), "."))
    } else {
      file
    })
  })
  urea <- reactive(if (!is.null(urea_file()$data)) urea_file())
  output$urea_state <- renderUI({
    if (!is.null(urea_file()$problem)) return(p(class = "problem", role = "alert", urea_file()$problem))
    if (is.null(urea())) hint("Without this table, protein oxidation is taken as zero.")
  })
  output$duration_ui <- renderUI(if (!is.null(urea())) {
    number("duration", "Exercise duration (min)", keep("duration", max(times())), min = 1)
  })

  # Settings to R calls, then results
  settings <- reactive({
    data <- data()
    keys <- intersect(c("id", "protocol", "time"), names(data))
    percent <- c("vo2", "vco2", "volume", "protein")
    stated <- lapply(stats::setNames(nm = c(percent, "rexp", "rexo", "rpla", "rref")), \(x) {
      value <- input[[paste0("u_", x)]]
      if (length(value) && !is.na(value)) if (x %in% percent) value / 100 else value
    })
    tracer <- length(rexo()) > 0
    args <- list(
      time_range = if (length(times()) > 1) as.numeric(req(input$time_range)),
      aggregate = if (anyDuplicated(data[keys])) TRUE,
      control_protocol = if (tracer) input$control,
      rref_by_subject = if (tracer && identical(input$own_background, "own")) TRUE,
      exercise_duration = if (!is.null(urea())) input$duration
    )
    drop_null <- \(x) x[!vapply(x, is.null, logical(1))]
    list(
      cols = as.list(cols()), unit = input$unit, rexo = rexo(), args = drop_null(args),
      urea_names = names(urea()$data), uncertainty = drop_null(stated),
      constants = lapply(stats::setNames(nm = names(constant_choices)), \(part) input[[part]])
    )
  })
  analysis <- reactive({
    code <- analysis_code(settings())
    data <- data()
    protein <- list()
    if (!is.null(urea())) {
      req(!is.null(input$duration))
      if (!isTRUE(input$duration > 0)) return(list(problem = "Give an exercise duration above 0 min, under \u201cProtein from urea\u201d."))
      protein <- check_urea(data, urea()$data)
      if (!is.null(protein$problem)) return(protein)
    }
    run <- tryCatch(run_code(code, data, urea()$data), error = \(e) list(problem = cli::ansi_strip(conditionMessage(e))))
    run$warnings <- c(protein$note, run$warnings)
    run
  })
  results <- reactive(req(analysis()$results))
  values <- reactive(values_table(results(), settings()$args$control_protocol))
  constants <- reactive(results()@constants)
  # Without urea, protein is an assumption (zero), not a result: leave its rows out
  measured <- function(rows) if (is.null(urea())) rows[!names(rows) %in% c("protein_ox", "pct_protein")] else rows

  output$ready <- reactive(length(problems()) == 0 && is.null(analysis()$problem))
  outputOptions(output, "ready", suspendWhenHidden = FALSE)
  output$notice <- renderUI({
    if (length(problems())) return(div(class = "blocked", h2("Match the columns"), lapply(problems(), p),
                                       hint("Use \u201cColumns\u201d in the panel on the left.")))
    if (!is.null(analysis()$problem)) {
      return(div(class = "blocked", h2("The analysis stopped"), p(class = "problem", role = "alert", analysis()$problem)))
    }
    waiting <- if (has_tracer() && !length(rexo())) {
      "Choose the control trial and give the \u03b4\u00b9\u00b3C of the ingested carbohydrate to separate its oxidation."
    }
    lapply(c(waiting, analysis()$warnings), \(x) p(class = "note", x))
  })

  # Rates
  output$rates_view <- renderUI(if (!is.null(cho_parts(values()))) {
    radioButtons("rates_show", "Show", c("CHO and fat" = "all", "Sources of CHO" = "sources"),
                 selected = isolate(input$rates_show), inline = TRUE)
  })
  output$subject_picker <- renderUI({
    picker("subject", "Subjects", c("All (group mean)" = "", as.character(sort(unique(data()$id)))),
           isolate(input$subject))
  })
  subject <- reactive(if (length(input$subject) && nzchar(input$subject)) input$subject)
  long <- reactive({
    vars <- rates_vars(values(), if (!is.null(cho_parts(values()))) input$rates_show)
    rates_long(values(), vars, input$error, subject())
  })
  shown <- reactive(levels(droplevels(long()$series)))

  width <- \(id) session$clientData[[paste0("output_", id, "_width")]] %||% 900
  narrow <- reactive(width("rates_plot") < 560)
  panels <- reactive(length(unique(long()$protocol)))
  output$rates_equations <- renderUI(equations_ui(shown(), \(v) rate_equation(v, constants()), if (!is.null(urea())) {
    paste0(
      sprintf("In the equations of total CHO and fat, %s and %s are nonprotein volumes: %.4f L O<sub>2</sub> and %.4f L CO<sub>2</sub> are subtracted per gram of protein.",
              vo2, vco2, constants()$protein_vo2, constants()$protein_vco2),
      if ("cho_exo" %in% shown()) sprintf(" The \u00b9\u00b3C equations use the measured %s.", vco2)
    )
  }, long = "cho_exo" %in% shown()))
  output$rates_plot <- renderPlot(
    plot_rates(long(), text_font, paper, ncol = if (narrow()) 1, width = width("rates_plot")),
    res = 96, height = \() if (narrow()) 280 * max(1, panels()) else if (panels() > 3) 640 else 380,
    alt = reactive(if (!length(shown())) no_values else {
      paste("Oxidation rate over time in g/min for", paste(series[shown(), "label"], collapse = ", "),
            "by protocol. The table below gives the values.")
    })
  )
  output$rates_tip <- renderUI({
    hover <- req(input$rates_hover)
    point <- nearPoints(long(), hover, xvar = "time", yvar = "value", panelvar1 = "protocol", threshold = 24, maxpoints = 1)
    req(nrow(point) == 1)
    error <- if (is.finite(point$error)) sprintf(" \u00b1 %.2f", point$error)
    div(class = "tip", style = sprintf("left:%.0fpx;top:%.0fpx", hover$coords_css$x, hover$coords_css$y),
        strong(series[as.character(point$series), "label"]), br(),
        paste0(sprintf("%.2f", point$value), error, " g/min at ", point$time, " min"))
  })
  subject_text <- reactive(paste0(
    "Subject ", subject(), if (any(is.finite(long()$error))) ". The bars show the standard uncertainty of each value"
  ))
  output$subject_note <- renderUI(if (!is.null(subject())) {
    hint(paste0(subject_text(), ". The statistic applies to the group means."))
  })
  output$rates_table <- renderUI({
    df <- if (is.null(subject())) values() else values()[as.character(values()$id) == subject(), ]
    if (!nrow(df)) return(hint(no_values))
    span <- range(df$time)
    tagList(
      h2(if (span[1] == span[2]) paste("At", span[1], "min") else sprintf("Mean from %g to %g min", span[1], span[2])),
      summary_ui(df, measured(c(
        cho_total = "Total CHO (g/min)", cho_exo = "Exogenous CHO (g/min)", cho_endo = "Endogenous CHO (g/min)",
        cho_liv = "Liver glucose (g/min)", cho_mus = "Muscle CHO (g/min)", fat_total = "Fat (g/min)",
        protein_ox = "Protein (g/min)", rer = "RER", vo2_lmin = "VO\u2082 (L/min)", vco2_lmin = "VCO\u2082 (L/min)"
      )), input$error)
    )
  })

  # Energy
  output$energy_equations <- renderUI(equations_ui(
    intersect(rownames(series), energy_long(values())$series), \(v) energy_equation(v, constants()), energy_note(values())
  ))
  output$energy_plot <- renderPlot(
    plot_energy(values(), text_font, paper, width("energy_plot")), res = 96, height = \() {
      trials <- levels(values()$protocol)
      lines <- lengths(strsplit(wrap_name(trials, bar_name(width("energy_plot"))), "\n"))
      90 + max(80, 20 * lines + 16) * length(trials)
    },
    alt = "Share of energy from each source, by protocol. The table below gives the values."
  )
  output$energy_table <- renderUI(tagList(
    h2("Energy and shares"),
    summary_ui(values(), measured(c(
      e_total = "Energy (kcal/min)", pct_cho_total = "Total CHO (%)", pct_cho_exo = "Exogenous CHO (%)",
      pct_cho_endo = "Endogenous CHO (%)", pct_cho_liv = "Liver glucose (%)", pct_cho_mus = "Muscle CHO (%)",
      pct_fat = "Fat (%)", pct_protein = "Protein (%)"
    )), input$error, digits = 1)
  ))

  # Uncertainty
  known <- reactive(intersect(rownames(series), unique(results()@uncertainty$variable)))
  output$budget_picker <- renderUI(if (length(known())) {
    first <- if ("cho_exo" %in% known()) "cho_exo" else "cho_total"
    picker("budget_var", "Rate", stats::setNames(known(), series[known(), "label"]), isolate(input$budget_var) %||% first)
  })
  output$budget <- renderUI({
    if (!length(known())) {
      return(p("No uncertainty is stated and the data hold no replicates.
               Enter values under \u201cMeasurement uncertainty\u201d on the left."))
    }
    req(input$budget_var %in% known())
    budget_ui(results(), input$budget_var)
  })
  output$constants <- renderUI(constants_ui(do.call(compare_constants, c(
    list(req(analysis()$study), sets = constant_sets(settings()$constants), vars = c("cho_total", "fat_total"),
         by = if (length(protocols())) "protocol"),
    settings()$args
  )), levels(values()$protocol)))

  # Data check and values
  issues <- reactive(results()@settings$validation@issues)
  output$issue_count <- renderText({
    n <- sum(issues()$severity != "info")
    if (n > 0) paste0("(", n, ")") else ""
  })
  output$issues <- renderUI(issues_ui(issues()))
  output$values <- renderUI(values_ui(measured(values())))

  # Downloads
  stem <- reactive(tools::file_path_sans_ext(study_file()$name))
  output$template <- downloadHandler("example_study.csv", \(file) file.copy(example_file("example_study.csv"), file))
  output$urea_template <- downloadHandler("example_urea.csv", \(file) file.copy(example_file("example_urea.csv"), file))
  output$export_xlsx <- downloadHandler(\() paste0(stem(), "_oxidation.xlsx"), \(file) {
    k <- constants()
    chosen <- lapply(names(k$choices), \(part) constant_choices[[part]][[k$choices[[part]]]])
    writexl::write_xlsx(list(
      Values = values(),
      Summary = summarize_oxidation(values(), by = "protocol"),
      "Time course" = summarize_oxidation(values(), by = c("protocol", "time")),
      Constants = data.frame(part = names(k$choices), value = vapply(chosen, \(x) x$label, ""),
                             source = vapply(chosen, \(x) x$source, "")),
      "Data check" = issues()[c("category", "variable", "severity", "message", "n_affected", "threshold")]
    ), file)
  })
  output$export_pdf <- downloadHandler(\() paste0(stem(), "_figures.pdf"), \(file) {
    # Two rows of trials fit on a page 5 inches high
    open_pdf(file, height = 5 * max(1, ceiling(nlevels(values()$protocol) / 3) / 2))
    on.exit(grDevices::dev.off())
    views <- c("all", if (!is.null(cho_parts(values()))) "sources")
    one <- !is.null(subject())
    for (view in views) {
      print(plot_rates(rates_long(values(), rates_vars(values(), view), input$error, subject())) +
              ggplot2::labs(title = if (one) subject_text()))
    }
    # In the app, the equations name the colors
    print(plot_energy(values(), wrap = 30) + ggplot2::labs(title = if (one) "All subjects (group mean)") +
            ggplot2::theme(legend.position = "bottom"))
  })
  output$export_r <- downloadHandler(\() paste0(stem(), "_analysis.R"), \(file) {
    urea <- urea()
    same_name <- !is.null(urea) && tolower(urea$name) == tolower(study_file()$name)
    if (same_name) urea$read[[2]] <- paste0("urea_", urea$name)
    script <- script_text(c(
      rlang::expr(data <- !!study_file()$read),
      if (!is.null(urea)) rlang::expr(urea <- as.data.frame(!!urea$read)),
      data_code(settings()$cols), analysis_code(settings())
    ))
    if (same_name) {
      script <- append(script, paste("# The two files have the same name. Rename the urea file to", deparse(urea$read[[2]])), after = 1)
    }
    writeLines(script, file, useBytes = TRUE)
  })

  # Settings in closed sections, and links in the closed menu, must still work
  for (id in c("columns", "study_controls", "rexo_inputs", "duration_ui", "urea_state", "rates_view", "subject_picker",
               "budget_picker", "export_xlsx", "export_pdf", "export_r", "urea_template")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }
}

shinyApp(ui, server)
