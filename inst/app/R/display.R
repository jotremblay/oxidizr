# Figures, tables and equations of the app

`%||%` <- rlang::`%||%`

# One color per source, everywhere, in steps that stay apart with a color
# vision deficiency.
series <- data.frame(
  row.names = c("cho_total", "cho_exo", "cho_endo", "cho_liv", "cho_mus", "fat_total", "protein_ox"),
  label = c("Total CHO", "Exogenous", "Endogenous", "Liver", "Muscle", "Fat", "Protein"),
  color = c("#D26BA6", "#A31621", "#007A5E", "#5A4FA0", "#D9600E", "#DDAE14", "#33312E"),
  pct = c("pct_cho_total", "pct_cho_exo", "pct_cho_endo", "pct_cho_liv", "pct_cho_mus", "pct_fat", "pct_protein")
)
ink <- "#090909"
muted <- "#4a4a47"
paper <- "#fcfaf5"
no_values <- "No values to show here. They are missing or outside the time used."

# The results as one table, with the control trial first
values_table <- function(results, control = NULL) {
  df <- results@energy_contributions
  if (!"protocol" %in% names(df)) df$protocol <- "All data"
  df$protocol <- factor(df$protocol, levels = union(control, unique(df$protocol)))
  df
}

# The sources of CHO to show: liver and muscle for the trials with plasma values,
# endogenous for the other 13C trials
cho_parts <- function(df) {
  trials <- \(v) unique(as.character(df$protocol[is.finite(df[[v]] %||% rep(NA, nrow(df)))]))
  exo <- trials("cho_exo")
  liv <- trials("cho_liv")
  c(if (length(exo)) "cho_exo", if (length(setdiff(exo, liv))) "cho_endo", if (length(liv)) c("cho_liv", "cho_mus"))
}

rates_vars <- function(df, view) {
  if (identical(view, "sources")) return(intersect(rownames(series), c("cho_total", "cho_endo", cho_parts(df))))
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
    data.frame(protocol = s$protocol, time = s$time, series = rep(v, nrow(s)), value = x[[1]], error = x[[2]])
  }))
  long <- long[is.finite(long$value), ]
  # Liver and muscle take the place of endogenous in a trial where they are known at all times
  point <- paste(long$protocol, long$time)
  needed <- long$protocol[long$series == "cho_endo" & !point %in% point[long$series == "cho_liv"]]
  long <- long[long$series != "cho_endo" | long$protocol %in% needed, ]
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

# Break a long trial name over lines, so that the figure does not cut it
wrap_name <- function(x, width) {
  vapply(strwrap(as.character(x), width + 1, simplify = FALSE), \(lines) {
    paste(gsub(sprintf("(.{%d})(?=.)", width), "\\1\n", lines, perl = TRUE), collapse = "\n")
  }, "")
}

# `width` in pixels: keeps room for the series names right of the last point
plot_rates <- function(long, family = "", background = "white", ncol = NULL, width = 864) {
  if (!nrow(long)) { # for example a subject without VO2
    return(ggplot2::ggplot() +
      ggplot2::annotate("text", 0, 0, label = wrap_name(no_values, 36), color = ink, size = 3.9, family = family) +
      ggplot2::theme_void(base_family = family) +
      ggplot2::theme(plot.background = ggplot2::element_rect(fill = background, color = NA)))
  }
  panel <- (width - 60) / (ncol %||% ggplot2::wrap_dims(length(unique(long$protocol)))[2]) - 37
  room <- 104 / max(panel - 104, 100)
  times <- sort(unique(long$time))
  low <- min(0, long$value - ifelse(is.na(long$error), 0, long$error))
  high <- max(long$value + ifelse(is.na(long$error), 0, long$error))
  ends <- do.call(rbind, lapply(split(long, long$protocol, drop = TRUE), \(d) {
    last <- d[d$time == stats::ave(d$time, as.character(d$series), FUN = max), ]
    last$y <- spread(last$value, 0.065 * (high - low))
    last$end <- max(d$time)
    last$label <- paste0("    ", series[as.character(last$series), "label"]) # spaces keep it clear of the point
    last
  }))
  ggplot2::ggplot(long, ggplot2::aes(.data$time, .data$value, color = .data$series)) +
    ggplot2::geom_hline(yintercept = 0, color = muted, linewidth = 0.4) +
    ggplot2::geom_linerange(ggplot2::aes(ymin = .data$value - .data$error, ymax = .data$value + .data$error),
                            linewidth = 0.6, alpha = 0.55, na.rm = TRUE) +
    # from the last point of a line that ends early to its name
    ggplot2::geom_segment(data = ends[ends$time < ends$end, ], ggplot2::aes(xend = .data$end, yend = .data$y),
                          color = muted, linewidth = 0.3, linetype = "dotted") +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_point(ggplot2::aes(fill = .data$series), shape = 21, size = 3.2, stroke = 1, color = background) +
    ggplot2::geom_text(data = ends, ggplot2::aes(.data$end, .data$y, label = .data$label),
                       color = ink, hjust = 0, size = 3.9, family = family) +
    ggplot2::facet_wrap(~protocol, ncol = ncol,
                        labeller = ggplot2::as_labeller(\(x) wrap_name(x, max(8, floor(panel / 12))))) +
    ggplot2::coord_cartesian(clip = "off") + # the first point and the longest name can pass the edge
    ggplot2::scale_color_manual(values = stats::setNames(series$color, rownames(series)), aesthetics = c("color", "fill")) +
    ggplot2::scale_x_continuous(breaks = if (length(times) <= 8) times else ggplot2::waiver(),
                                expand = ggplot2::expansion(mult = c(0.05, room))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(if (low < 0) 0.05 else 0, 0.05))) +
    ggplot2::labs(x = "Time (min)", y = "Oxidation rate (g/min)") +
    app_theme(family, background)
}

# The segments of the energy bars. Each trial gets the finest split of CHO whose
# mean shares add up to its total CHO. They do not when, for example, some
# subjects have no plasma values.
energy_long <- function(df) {
  vars <- rownames(series)[series$pct %in% names(df)]
  s <- summarize_oxidation(df, vars = series[vars, "pct"], by = "protocol")
  long <- do.call(rbind, lapply(seq_len(nrow(s)), \(i) {
    share <- stats::setNames(unlist(s[i, paste0(series[vars, "pct"], "_mean")]), vars)
    split <- Find(\(x) isTRUE(abs(sum(share[x]) - share[["cho_total"]]) < 0.5),
                  list(c("cho_exo", "cho_liv", "cho_mus"), c("cho_exo", "cho_endo"))) %||% "cho_total"
    drawn <- c(split, "fat_total", "protein_ox")
    data.frame(protocol = s$protocol[i], series = drawn, value = unname(share[drawn]))
  }))
  long[is.finite(long$value) & long$value != 0, ]
}

# Why a bar shows fewer sources than the table
energy_note <- function(df) {
  drawn <- energy_long(df)
  coarse <- Filter(\(p) !all(cho_parts(df[df$protocol == p, ]) %in% drawn$series[drawn$protocol == p]), levels(df$protocol))
  if (length(coarse)) paste0(
    "The figure shows fewer sources of CHO than the table for ", htmltools::htmlEscape(paste(coarse, collapse = ", ")),
    ", because some subjects or times have no \u03b4\u00b9\u00b3C value for them."
  )
}

# Characters per line of a trial name left of its bar
bar_name <- function(width) max(12, floor(width / 48))

plot_energy <- function(df, family = "", background = "white", width = 864, wrap = bar_name(width)) {
  names <- wrap_name(levels(df$protocol), wrap)
  bar <- max(width - 130 - 9 * max(nchar(unlist(strsplit(names, "\n")))), 120) # pixels, without the names and totals
  s <- summarize_oxidation(df, vars = "e_total", by = "protocol")
  long <- energy_long(df)
  long$series <- factor(long$series, levels = rev(rownames(series)))
  # A negative share (net rates) is drawn left of 0, so the other shares go past 100
  low <- min(0, tapply(pmin(long$value, 0), long$protocol, sum), na.rm = TRUE)
  high <- max(100, tapply(pmax(long$value, 0), long$protocol, sum), na.rm = TRUE)
  long$text <- ifelse(abs(long$value) * bar / (high - low) >= 30, paste0(round(long$value), "%"), "")
  long$text_color <- ifelse(long$series %in% c("fat_total", "cho_total", "cho_mus"), ink, "#ffffff")
  s$total <- sprintf("%.1f kcal/min", s$e_total_mean)

  ggplot2::ggplot(long, ggplot2::aes(.data$value, .data$protocol)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$series), width = 0.5, color = background, linewidth = 1) +
    ggplot2::geom_text(ggplot2::aes(label = .data$text, color = .data$text_color, group = .data$series),
                       position = ggplot2::position_stack(vjust = 0.5), size = 4, family = family) +
    ggplot2::geom_text(data = s, ggplot2::aes(x = high + 2, label = .data$total), color = ink, hjust = 0,
                       size = 4, family = family) +
    (if (low < 0) ggplot2::geom_vline(xintercept = 0, color = ink, linewidth = 0.6)) +
    ggplot2::scale_fill_manual(NULL, values = stats::setNames(series$color, rownames(series)), breaks = rownames(series),
                               labels = stats::setNames(series$label, rownames(series))) +
    ggplot2::scale_color_identity() +
    ggplot2::scale_x_continuous(breaks = seq(0, 100, if (bar < high - low) 50 else 25), expand = ggplot2::expansion(mult = c(0, 110 / bar))) +
    ggplot2::scale_y_discrete(limits = rev, labels = stats::setNames(names, levels(df$protocol))) +
    ggplot2::labs(x = "Share of energy (%)", y = NULL) +
    app_theme(family, background) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   axis.text.y = ggplot2::element_text(face = "bold", color = ink, size = 13))
}

# A PDF that keeps every character of the trial names. pdf() replaces those
# outside Latin-1, so it is only used where the other devices do not open.
open_pdf <- function(file, width = 9, height = 5) {
  before <- grDevices::dev.cur()
  if (capabilities("aqua")) try(grDevices::quartz(type = "pdf", file = file, width = width, height = height), silent = TRUE)
  if (grDevices::dev.cur() == before) {
    try(suppressWarnings(grDevices::cairo_pdf(file, width, height, onefile = TRUE)), silent = TRUE)
  }
  if (grDevices::dev.cur() == before) grDevices::pdf(file, width, height)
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
  paste("rate \u00d7", format(factor, nsmall = 2), "kcal/g")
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
  if (!length(vars)) return(htmltools::p(class = "hint", no_values))
  s <- summarize_oxidation(df, vars = names(vars), by = "protocol")
  cell <- function(v) {
    m <- s[[paste0(v, "_mean")]]
    e <- half_width(s, v, error)
    f <- \(x) formatC(x, format = "f", digits = digits)
    ifelse(!is.finite(m), "\u2013",
           ifelse(!is.finite(e), f(m),
                  if (error == "ci") sprintf("%s [%s, %s]", f(m), f(m - e), f(m + e)) else paste(f(m), "\u00b1", f(e))))
  }
  # The n of a value, when fewer subjects have it than the n of its column
  fewer <- function(v) {
    n <- vapply(s$protocol, \(p) length(unique(df$id[df$protocol == p & is.finite(df[[v]])])), 1L)
    ifelse(n > 0 & n < s$n, sprintf(" <small>n = %d</small>", n), "")
  }
  # Subjects with a value at some of their times only, or at fewer times than another subject
  some_times <- function(v) {
    vapply(s$protocol, \(p) {
      d <- df[df$protocol == p, ]
      has <- is.finite(d[[v]])
      times <- lengths(lapply(split(d$time[has], as.character(d$id[has])), unique))
      any(d$id[!has] %in% d$id[has]) || length(unique(times)) > 1
    }, logical(1))
  }
  shiny::tagList(
    html_table(
      c("", sprintf("%s <small>n = %d</small>", htmltools::htmlEscape(s$protocol), s$n)),
      lapply(names(vars), \(v) {
        c(vars[[v]], lapply(paste0(cell(v), ifelse(some_times(v), " *", ""), fewer(v)), shiny::HTML))
      })
    ),
    if (any(vapply(names(vars), \(v) any(some_times(v)), logical(1)))) {
      shiny::p(class = "hint", "* Some subjects have no value at some times. Their mean covers the times that they have.")
    }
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
    change <- \(v) if (x$set == first$set[1]) "" else sprintf("%+.1f%%", 100 * (x[[v]] - ref[[v]]) / abs(ref[[v]]))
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
