# Figures, tables and equations of the app

`%||%` <- rlang::`%||%`

# One color per source, everywhere. The hues are those of the package plots
# (pink total, red exogenous, orange endogenous, yellow fat, black protein) in
# steps that stay apart with a color vision deficiency.
series <- data.frame(
  row.names = c("cho_total", "cho_exo", "cho_endo", "cho_liv", "cho_mus", "fat_total", "protein_ox"),
  label = c("Total CHO", "Exogenous", "Endogenous", "Liver", "Muscle", "Fat", "Protein"),
  color = c("#D26BA6", "#A31621", "#D9600E", "#5A4FA0", "#D9600E", "#DDAE14", "#33312E"),
  pct = c("pct_cho_total", "pct_cho_exo", "pct_cho_endo", "pct_cho_liv", "pct_cho_mus", "pct_fat", "pct_protein")
)
ink <- "#090909"
muted <- "#4a4a47"
paper <- "#fcfaf5"

# The results as one table, with the control trial first
values_table <- function(results, control = NULL) {
  df <- results@energy_contributions
  if (!"protocol" %in% names(df)) df$protocol <- "All data"
  df$protocol <- factor(df$protocol, levels = union(control, unique(df$protocol)))
  df
}

# The finest split of CHO that the data allow
cho_parts <- function(df) {
  has <- \(v) !is.null(df[[v]]) && any(is.finite(df[[v]]))
  if (has("cho_liv")) c("cho_exo", "cho_liv", "cho_mus") else if (has("cho_exo")) c("cho_exo", "cho_endo")
}

rates_vars <- function(df, view) {
  if (identical(view, "sources")) return(c("cho_total", cho_parts(df)))
  c("cho_total", "fat_total", if (any(df$protein_ox != 0, na.rm = TRUE)) "protein_ox")
}

error_names <- c("Mean \u00b1 SD" = "sd", "Mean \u00b1 SE" = "se", "Mean, 95% CI" = "ci")

half_width <- function(summary, var, error) {
  if (error == "ci") return((summary[[paste0(var, "_ci_high")]] - summary[[paste0(var, "_ci_low")]]) / 2)
  summary[[paste0(var, "_", error)]]
}

# Long table for the figure: group means, or one subject with its uncertainty
rates_long <- function(df, vars, error = "sd", subject = NULL) {
  if (is.null(subject)) {
    s <- summarize_oxidation(df, vars = vars, by = c("protocol", "time"))
    get <- \(v) list(s[[paste0(v, "_mean")]], half_width(s, v, error))
  } else {
    s <- df[as.character(df$id) == subject, ]
    get <- \(v) list(s[[v]], s[[paste0(v, "_u")]] %||% rep(NA_real_, nrow(s)))
  }
  long <- do.call(rbind, lapply(vars, \(v) {
    x <- get(v)
    data.frame(protocol = s$protocol, time = s$time, series = v, value = x[[1]], error = x[[2]])
  }))
  long <- long[is.finite(long$value), ]
  long$series <- factor(long$series, levels = vars)
  long
}

app_theme <- function(family, background) {
  ggplot2::theme_minimal(base_size = 13, base_family = family) +
    ggplot2::theme(
      text = ggplot2::element_text(color = ink),
      axis.text = ggplot2::element_text(color = muted, size = 11),
      axis.title = ggplot2::element_text(color = muted, size = 12),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, size = 13, margin = ggplot2::margin(0, 0, 10, 0)),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#e6e1d4", linewidth = 0.4),
      panel.spacing = ggplot2::unit(28, "pt"),
      plot.background = ggplot2::element_rect(fill = background, color = NA),
      legend.position = "none"
    )
}

# Move labels up until each is `gap` above the one below
spread <- function(y, gap) {
  o <- order(y)
  for (i in seq_along(o)[-1]) y[o[i]] <- max(y[o[i]], y[o[i - 1]] + gap)
  y
}

# `width` in pixels: keeps room for the series names right of the last point
plot_rates <- function(long, family = "", background = "white", ncol = NULL, width = 864) {
  panel <- (width - 60) / (ncol %||% ggplot2::wrap_dims(length(unique(long$protocol)))[2]) - 37
  room <- 104 / max(panel - 104, 100)
  times <- sort(unique(long$time))
  low <- min(0, long$value - ifelse(is.na(long$error), 0, long$error))
  high <- max(long$value + ifelse(is.na(long$error), 0, long$error))
  ends <- do.call(rbind, lapply(split(long, long$protocol, drop = TRUE), \(d) {
    last <- d[d$time == max(d$time), ]
    last$y <- spread(last$value, 0.065 * (high - low))
    last$label <- paste0("    ", series[as.character(last$series), "label"]) # spaces keep it clear of the point
    last
  }))
  ggplot2::ggplot(long, ggplot2::aes(.data$time, .data$value, color = .data$series)) +
    ggplot2::geom_hline(yintercept = 0, color = muted, linewidth = 0.4) +
    ggplot2::geom_linerange(ggplot2::aes(ymin = .data$value - .data$error, ymax = .data$value + .data$error),
                            linewidth = 0.6, alpha = 0.55, na.rm = TRUE) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_point(ggplot2::aes(fill = .data$series), shape = 21, size = 3.2, stroke = 1, color = background) +
    ggplot2::geom_text(data = ends, ggplot2::aes(y = .data$y, label = .data$label),
                       color = ink, hjust = 0, size = 3.9, family = family) +
    ggplot2::facet_wrap(~protocol, ncol = ncol) +
    ggplot2::scale_color_manual(values = stats::setNames(series$color, rownames(series)), aesthetics = c("color", "fill")) +
    ggplot2::scale_x_continuous(breaks = if (length(times) <= 8) times else ggplot2::waiver(),
                                expand = ggplot2::expansion(mult = c(0.05, room))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(if (low < 0) 0.05 else 0, 0.05))) +
    ggplot2::labs(x = "Time (min)", y = "Oxidation rate (g/min)") +
    app_theme(family, background)
}

plot_energy <- function(df, family = "", background = "white", width = 864) {
  bar <- max(width - 130 - 9 * max(nchar(levels(df$protocol))), 120) # pixels, without the names and totals
  parts <- cho_parts(df)
  vars <- c("cho_total", parts, "fat_total", "protein_ox")
  s <- summarize_oxidation(df, vars = c(series[vars, "pct"], "e_total"), by = "protocol")
  mean_of <- \(v) s[[paste0(series[v, "pct"], "_mean")]]
  split_known <- if (is.null(parts)) rep(FALSE, nrow(s)) else is.finite(mean_of(parts[1]))
  long <- do.call(rbind, lapply(vars, \(v) {
    value <- mean_of(v)
    if (v == "cho_total") value[split_known] <- NA
    if (v %in% parts) value[!split_known] <- NA
    data.frame(protocol = s$protocol, series = v, value = value)
  }))
  long <- long[is.finite(long$value) & long$value != 0, ]
  long$series <- factor(long$series, levels = rev(vars))
  # A negative share (net rates) is drawn left of 0, so the other shares go past 100
  low <- min(0, tapply(pmin(long$value, 0), long$protocol, sum), na.rm = TRUE)
  high <- max(100, tapply(pmax(long$value, 0), long$protocol, sum), na.rm = TRUE)
  long$text <- ifelse(abs(long$value) * bar / (high - low) >= 30, paste0(round(long$value), "%"), "")
  long$text_color <- ifelse(long$series %in% c("fat_total", "cho_total", "cho_endo", "cho_mus"), ink, "#ffffff")
  s$total <- sprintf("%.1f kcal/min", s$e_total_mean)

  ggplot2::ggplot(long, ggplot2::aes(.data$value, .data$protocol)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$series), width = 0.5, color = background, linewidth = 1) +
    ggplot2::geom_text(ggplot2::aes(label = .data$text, color = .data$text_color, group = .data$series),
                       position = ggplot2::position_stack(vjust = 0.5), size = 4, family = family) +
    ggplot2::geom_text(data = s, ggplot2::aes(x = high + 2, label = .data$total), color = ink, hjust = 0,
                       size = 4, family = family) +
    (if (low < 0) ggplot2::geom_vline(xintercept = 0, color = ink, linewidth = 0.6)) +
    ggplot2::scale_fill_manual(values = stats::setNames(series$color, rownames(series))) +
    ggplot2::scale_color_identity() +
    ggplot2::scale_x_continuous(breaks = seq(0, 100, 25), expand = ggplot2::expansion(mult = c(0, 110 / bar))) +
    ggplot2::scale_y_discrete(limits = rev) +
    ggplot2::labs(x = "Share of energy (%)", y = NULL) +
    app_theme(family, background) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   axis.text.y = ggplot2::element_text(face = "bold", color = ink, size = 13))
}

# ---- Equations: each color with the calculation behind it ----

vo2 <- "VO<sub>2</sub>"
vco2 <- "VCO<sub>2</sub>"
r <- \(x) paste0("R<sub>", x, "</sub>")

# "4.6143 VCO2 - 3.2746 VO2", the positive term first
gas_terms <- function(k_vo2, k_vco2) {
  k <- c(k_vo2, k_vco2)
  gas <- c(vo2, vco2)
  o <- order(-k)
  sprintf("%.4f\u2009%s \u2212 %.4f\u2009%s", k[o[1]], gas[o[1]], abs(k[o[2]]), gas[o[2]])
}

rate_equation <- function(var, k) {
  bracket <- \(a, b) sprintf("%s (%s \u2212 %s) / (%s \u2212 %s) / %.4f",
                             vco2, r(a), r("ref"), r(b), r("ref"), k$co2_cho_ratio)
  switch(var,
    cho_total = gas_terms(k$cho_vo2, k$cho_vco2),
    fat_total = gas_terms(k$fat_vo2, k$fat_vco2),
    protein_ox = sprintf("%.4f \u00d7 urea lost / duration", k$protein_urea),
    cho_exo = bracket("exp", "exo"),
    cho_endo = "total \u2212 exogenous",
    cho_liv = paste(bracket("exp", "pla"), "\u2212 exogenous"),
    cho_mus = "total \u2212 exogenous \u2212 liver"
  )
}

energy_equation <- function(var, k) {
  factor <- if (startsWith(var, "cho")) k$energy$cho else if (var == "fat_total") k$energy$fat else k$energy$protein
  sprintf("rate \u00d7 %.2f kcal/g", factor)
}

equations_ui <- function(vars, equation, note = NULL, long = FALSE) {
  shiny::tagList(
    shiny::tags$dl(class = paste("equations", if (long) "long"), lapply(vars, \(v) shiny::div(
      shiny::tags$dt(shiny::span(class = "swatch", style = paste0("background:", series[v, "color"])),
                     series[v, "label"]),
      shiny::tags$dd(shiny::HTML(equation(v)))
    ))),
    if (!is.null(note)) shiny::p(class = "hint", shiny::HTML(note))
  )
}

# ---- Tables ----

html_table <- function(header, rows, class = NULL) {
  shiny::div(class = "table-scroll", shiny::tags$table(
    class = paste("values", class),
    shiny::tags$thead(shiny::tags$tr(lapply(header, \(h) shiny::tags$th(scope = "col", shiny::HTML(h))))),
    shiny::tags$tbody(lapply(rows, \(row) shiny::tags$tr(
      shiny::tags$th(scope = "row", row[[1]]), lapply(row[-1], shiny::tags$td)
    )))
  ))
}

# `vars`: names are the columns of df, values are the row labels
summary_ui <- function(df, vars, error = "sd", digits = 2) {
  vars <- vars[vapply(names(vars), \(v) any(is.finite(df[[v]])), logical(1))]
  s <- summarize_oxidation(df, vars = names(vars), by = "protocol")
  cell <- function(v) {
    m <- s[[paste0(v, "_mean")]]
    e <- half_width(s, v, error)
    f <- \(x) formatC(x, format = "f", digits = digits)
    ifelse(!is.finite(m), "\u2013",
           ifelse(!is.finite(e), f(m),
                  if (error == "ci") sprintf("%s [%s, %s]", f(m), f(m - e), f(m + e)) else paste(f(m), "\u00b1", f(e))))
  }
  html_table(
    c("", sprintf("%s <small>n = %d</small>", htmltools::htmlEscape(s$protocol), s$n)),
    lapply(names(vars), \(v) c(vars[[v]], as.list(cell(v))))
  )
}

value_columns <- c(
  id = "Subject", protocol = "Protocol", time = "Time", vo2_lmin = "VO\u2082 (L/min)", vco2_lmin = "VCO\u2082 (L/min)",
  rer = "RER", cho_total = "Total CHO (g/min)", cho_exo = "Exogenous (g/min)", cho_endo = "Endogenous (g/min)",
  cho_pla = "Plasma glucose (g/min)", cho_liv = "Liver (g/min)", cho_mus = "Muscle (g/min)",
  fat_total = "Fat (g/min)", protein_ox = "Protein (g/min)", e_total = "Energy (kcal/min)"
)

values_ui <- function(df) {
  cols <- value_columns[names(value_columns) %in% names(df)]
  df <- df[order(df$id, df$protocol, df$time), names(cols)]
  df[] <- lapply(names(cols), \(v) {
    x <- df[[v]]
    if (v %in% c("id", "protocol", "time")) return(as.character(x))
    ifelse(is.finite(x), formatC(x, format = "f", digits = 3), "\u2013")
  })
  html_table(cols, lapply(seq_len(nrow(df)), \(i) as.list(df[i, ])), class = "dense")
}

source_names <- c(
  vo2 = "VO\u2082", vco2 = "VCO\u2082", volume = "Volume, shared by both gases", rexp = "Breath \u03b4\u00b9\u00b3C",
  rexo = "Ingested \u03b4\u00b9\u00b3C", rpla = "Plasma glucose \u03b4\u00b9\u00b3C", rref = "Background \u03b4\u00b9\u00b3C",
  rref_subject = "Background \u03b4\u00b9\u00b3C of each subject", rref_mean = "Background \u03b4\u00b9\u00b3C, control group mean",
  protein = "Protein"
)

budget_ui <- function(results, var) {
  budget <- uncertainty_budget(results, var, by = if ("protocol" %in% names(results@oxidation_rates)) "protocol")
  budget <- budget[is.finite(budget$share) & budget$share > 0, ]
  if (is.null(budget$protocol)) budget$protocol <- "All data"
  rows <- lapply(seq_len(nrow(budget)), \(i) {
    b <- budget[i, ]
    list(source_names[[b$source]], b$protocol, b$kind, sprintf("%.3f", b$contribution),
         shiny::div(class = "share", shiny::div(style = sprintf("width:%.1f%%", 100 * b$share)),
                    shiny::span(if (b$share < 0.005) "<1%" else sprintf("%.0f%%", 100 * b$share))))
  })
  html_table(c("Source", "Protocol", "Kind", "\u00b1 g/min", "Share of variance"), rows, class = "budget")
}

# `protocols` gives the order of the trials
constants_ui <- function(comparison, protocols) {
  set <- factor(comparison$set, levels = unique(comparison$set))
  if (!is.null(comparison$protocol)) comparison <- comparison[order(set, match(comparison$protocol, protocols)), ]
  first <- comparison[comparison$set == comparison$set[1], ]
  rows <- lapply(seq_len(nrow(comparison)), \(i) {
    x <- comparison[i, ]
    ref <- if (is.null(x$protocol)) first else first[first$protocol == x$protocol, ]
    change <- \(v) if (x$set == first$set[1]) "" else sprintf("%+.1f%%", 100 * (x[[v]] / ref[[v]] - 1))
    list(if (i == 1 || x$set != comparison$set[i - 1]) x$set else "", x$protocol %||% "All data",
         sprintf("%.2f", x$cho_total_mean), change("cho_total_mean"),
         sprintf("%.2f", x$fat_total_mean), change("fat_total_mean"))
  })
  html_table(c("Option", "Protocol", "Total CHO (g/min)", "Change", "Fat (g/min)", "Change"), rows)
}

issues_ui <- function(issues) {
  if (nrow(issues) == 0) return(shiny::p("The checks found no problem."))
  issues <- issues[order(match(issues$severity, c("error", "warning", "info"))), ]
  shiny::tags$ul(class = "issues", lapply(seq_len(nrow(issues)), \(i) {
    x <- issues[i, ]
    ids <- unique(unlist(x$subject_ids))
    shiny::tags$li(
      class = x$severity,
      shiny::tags$strong(c(error = "Error", warning = "Warning", info = "Note")[[x$severity]]),
      shiny::div(
        shiny::p(x$message),
        shiny::p(class = "hint", paste(c(
          if (length(ids)) paste0(if (length(ids) == 1) "Subject " else "Subjects ", paste(ids, collapse = ", "), "."),
          if (x$n_affected > 0) paste0(x$n_affected, if (x$n_affected == 1) " value." else " values."),
          if (nzchar(x$threshold)) paste0("Limit: ", x$threshold, ".")
        ), collapse = " "))
      )
    )
  }))
}
