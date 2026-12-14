# =============================================================================
#  app.R – master-dashboard
#  Tabs: Data · Methods · Simulation · Empirical Study
#  Daten kommen vorberechnet aus data/indices.rds (scripts/02_prepare_data.R)
#
#  Sidebar  = nur globale Auswahl (Index, Zeitraum, sichtbare Abschnitte)
#  Abschnitt = eigene Auswahl direkt in der jeweiligen Karte
# =============================================================================

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(markdown)   # für includeMarkdown(); explizit laden, damit Shinylive es mitpackt

source("helpers.R")

# Schwellengitter für 1.5 und den Extremalindex-Plot (1.10): 0,60 bis 0,95 in 0,05er-Schritten, danach 0,955 bis 0,995 in 0,005er-Schritten
Q_GRID <- round(c(seq(0.60, 0.95, by = 0.05), seq(0.955, 0.995, by = 0.005)), 3)
exi_df <- function(x, qs = Q_GRID)                       # überschreibt die Version aus helpers.R (dort anderes Gitter)
  data.frame(q = qs, theta = vapply(qs, function(q) tryCatch(ferro_segers(x, unname(quantile(x, q))), error = function(e) NA_real_), numeric(1)))
source("sim_tab.R", local = TRUE)
source("start_tab.R", local = TRUE)

DB   <- readRDS("data/indices.rds")
META <- DB$meta
DAT  <- DB$data

SERIES_STAT <- SERIES[SERIES != "price"]   # ohne Preis (nicht stationär)

OVERVIEW <- DAT |>
  group_by(index) |>
  summarise(Start = format(min(date)), End = format(max(date)), n = n(), .groups = "drop") |>
  right_join(META, by = "index") |>
  transmute(Index = index, Ticker = ticker, Country = country, Group = group, Start, End, n)

PLOTS <- c("1.1 Datenüberblick"    = "overview",
           "1.2 Zeitreihen"         = "ts",
           "1.3 Summary-Statistik"  = "stats",
           "1.4 ACF / PACF"         = "acf",
           "1.6 Normal-QQ"          = "qq",
           "1.7 Pareto-QQ"          = "pqq",
           "1.8 Hill-Plot"          = "hill",
           "1.9 Mean-Excess"        = "me",
           "1.10 Extremalindex"     = "exi",
           "1.11 Exceedances"       = "exc")
TAIL_PLOTS <- c("qq", "pqq", "hill", "me", "exi", "exc")

# ---- Rollierende GPD-Parameter + Extremalindex (für 5f) ----------------------
# GPD-ML (Nelder-Mead), xi auf (-0.2, 1.0) beschränkt
gpd_mle <- function(y) {
  nll <- function(par) {
    xi <- -0.2 + 1.2 * plogis(par[1]); sg <- exp(par[2]); z <- 1 + xi * y / sg
    if (any(z <= 0)) return(1e10)
    length(y) * log(sg) + (1 / xi + 1) * sum(log(z))
  }
  o <- optim(c(0, log(mean(y))), nll, method = "Nelder-Mead")
  c(xi = -0.2 + 1.2 * plogis(o$par[1]), sigma = exp(o$par[2]))
}

# Gleitendes Fenster (win Beobachtungen, Schritt step): je Fenster Schwelle u = q-Quantil des Fensters,
# GPD-ML auf die Exceedances, Ferro-Segers-Schätzer für theta. SE: asymptotisch (ML-Theorie).
roll_gpd <- function(x, dates, q, win, step = 20, min_exc = 25) {
  n <- length(x); if (n < win) return(NULL)
  out <- lapply(seq(win, n, by = step), function(e) {
    w <- x[(e - win + 1):e]; u <- unname(quantile(w, q)); y <- w[w > u] - u; k <- length(y)
    if (k < min_exc) return(NULL)
    f <- gpd_mle(y)
    data.frame(date = dates[e], k = k, shape = f[["xi"]], scale = f[["sigma"]],
               se_shape = (1 + f[["xi"]]) / sqrt(k),
               se_scale = f[["sigma"]] * sqrt(2 * (1 + f[["xi"]]) / k),
               theta = ferro_segers(w, u))
  })
  do.call(rbind, out)
}

# ---- UI-Bausteine ------------------------------------------------------------
# Abschnitt nur anzeigen, wenn in "Sections" angehakt (Eingaben bleiben erhalten)
show_if <- function(ids, ui) {
  cond <- paste(sprintf("input.plots && input.plots.indexOf('%s') > -1", ids), collapse = " || ")
  conditionalPanel(cond, ui)
}

# Abschnitt im selben Stil wie auf den anderen Seiten (sec() aus sim_tab.R): Nummer, Titel – Frage, Steuerleiste, Inhalt.
# Titel muss mit der Nummer beginnen, z. B. "1.3 Summary-Statistik – ...". Farbe nach Gruppe.
section <- function(title, controls = NULL, ...) {
  num <- sub(" .*", "", title); ttl <- sub("^[0-9.]+ ", "", title)
  n   <- suppressWarnings(as.integer(sub("^1\\.", "", num)))
  col <- if (is.na(n) || n <= 2) "#2980B9" else if (n <= 4) "#8E44AD" else "#C0392B"
  sec(num, col, ttl,
      if (!is.null(controls)) div(class = "d-flex flex-wrap gap-4 align-items-end mb-2", controls),
      ...)
}
ctrl <- function(...) div(style = "min-width: 220px;", ...)

data_sidebar <- sidebar(
  width = 300,
  selectizeInput("idx", "Index", choices = META$index, selected = c("S&P 500", "DAX"),
                 multiple = TRUE, options = list(plugins = list("remove_button"))),
  dateRangeInput("dates", "Period",
                 start = min(DAT$date), end = max(DAT$date),
                 min   = min(DAT$date), max = max(DAT$date)),
  checkboxGroupInput("plots", "Sections", PLOTS, selected = PLOTS)
)

data_main <- tagList(
  show_if("overview", section(
    "1.1 Datenüberblick – Welche Indizes und welchen Zeitraum haben wir?", NULL,
    tableOutput("tab_overview"),
    p(class = "text-muted small", "Source: Yahoo Finance (adjusted close), local currency, daily.")
  )),

  show_if("ts", section(
    "1.2 Zeitreihen – Wie sehen Preise und Renditen aus?",
    ctrl(selectizeInput("ts_series", "Series", SERIES, selected = c("price", "ret"),
                        multiple = TRUE, options = list(plugins = list("remove_button")))),
    plotOutput("p_ts", height = "auto")
  )),

  show_if("stats", section(
    "1.3 Summary-Statistik – Wie schief und schwerrandig sind die Renditen?",
    tagList(
      ctrl(selectInput("stats_series", "Series", SERIES_STAT, selected = "ret")),
      ctrl(input_switch("tests", "Show tests", value = TRUE))
    ),
    div(class = "tbl-stat", tableOutput("tab_stats"), uiOutput("tests_ui"))
  )),

  show_if("acf", section(
    "1.4 ACF / PACF – Gibt es Autokorrelation und Volatilitätscluster?",
    tagList(
      ctrl(selectizeInput("acf_series", "Series", SERIES_STAT, selected = c("ret", "abs"),
                          multiple = TRUE, options = list(plugins = list("remove_button")))),
      ctrl(sliderInput("maxlag", "Max. lag", min = 5, max = 100, value = 30, step = 5))
    ),
    plotOutput("p_acf", height = "auto")
  )),

  # Tail-Einstellungen gelten für alle Plots 1.6–1.11
  show_if(TAIL_PLOTS, section(
    "1.5 Tail-Einstellungen & Kennzahlen – Welche Schwelle, welche Tail-Kennzahlen?",
    tagList(
      ctrl(radioButtons("tail_input", "Tail input",
                        c("Losses L = −r" = "loss", "Residual losses −z (GJR-GARCH)" = "resid"))),
      ctrl(sliderInput("q", "Threshold u = quantile", min = 0.60, max = 0.995, value = 0.80, step = 0.005))
    ),
    tableOutput("tab_tail"),
    p(class = "text-muted small",
      "γ = extreme value index (Hill / reduced-bias Hill, Caeiro–Gomes–Pestana 2005), ",
      "θ = extremal index (Ferro–Segers intervals estimator), k = number of exceedances over u. ",
      "GARCH residuals are fitted on the full sample (in-sample filter).")
  )),
  show_if("qq",   section("1.6 Normal-QQ – Weichen die Verluste von der Normalverteilung ab?",                NULL, plotOutput("p_qq",   height = "auto"))),
  show_if("pqq",  section("1.7 Pareto-QQ – Ist der Rand pareto-artig?",          NULL, plotOutput("p_pqq",  height = "auto"))),
  show_if("hill", section("1.8 Hill-Plot – Wie schwer ist der Rand (ξ)?",        NULL, plotOutput("p_hill", height = "auto"))),
  show_if("me",   section("1.9 Mean-Excess – Ab welcher Schwelle ist eine GPD plausibel?",              NULL, plotOutput("p_me",   height = "auto"))),
  show_if("exi",  section("1.10 Extremalindex – Wie stark clustern Extreme (θ)?", NULL, plotOutput("p_exi",  height = "auto"))),
  show_if("exc",  section(
    "1.11 Exceedances – Wann treten die Überschreitungen auf?",
    ctrl(sliderInput("exc_win", "Rolling window (trading days)", min = 500, max = 3000, value = 1250, step = 250)),
    plotOutput("p_exc_par", height = "auto"),
    p(class = "text-muted small",
      "Rows: losses with exceedances over u (red; dashed = u), then rolling GPD scale σ, shape ξ and extremal index θ. Method: in each window the threshold is the q-quantile of the window (q = slider above); GPD fitted to the exceedances by maximum likelihood ",
      "(σ in loss units, ξ restricted to (−0.2, 1)); θ by the Ferro–Segers intervals estimator. Shaded band: asymptotic 95 % ML band ",
      "(ξ: ±1.96·(1+ξ)/√k, σ: ±1.96·σ·√(2(1+ξ)/k), k = exceedances per window); no band for θ. ",
      "Windows overlap, so neighbouring points are strongly dependent. Estimates are shown at the window end date."),
    div(class = "alert alert-warning mt-3", h6("Deutung"), uiOutput("exc_interp"))
  ))
)

# KaTeX (CDN) rendert $...$ und $$...$$ im Methods-Tab
katex_deps <- tagList(
  tags$link(rel = "stylesheet",
            href = "https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.css"),
  tags$script(src = "https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.js"),
  tags$script(src = "https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/contrib/auto-render.min.js"),
  tags$script(HTML("
    function renderMethodsMath() {
      if (typeof renderMathInElement === 'undefined') return;
      document.querySelectorAll('.methods, .sim-eq').forEach(function(el) {
        renderMathInElement(el, {
          delimiters: [
            {left: '$$', right: '$$', display: true},
            {left: '\\\\[', right: '\\\\]', display: true},
            {left: '$',  right: '$',  display: false},
            {left: '\\\\(', right: '\\\\)', display: false}
          ],
          throwOnError: false
        });
      });
    }
    window.addEventListener('load', renderMethodsMath);
    document.addEventListener('shown.bs.tab', renderMethodsMath);
    // dynamisch eingefügte Gleichungen (Simulation-Tab): Shiny-Events sind jQuery-Events, daher MutationObserver
    (function() {
      var timer = null;
      new MutationObserver(function() { clearTimeout(timer); timer = setTimeout(renderMethodsMath, 120); })
        .observe(document.documentElement, {childList: true, subtree: true});
    })();
  "))
)

placeholder <- function(title, text) {
  div(class = "p-4", style = "max-width: 900px;", h3(title), p(class = "text-muted", text))
}

ui <- page_navbar(
  title    = tags$span(class = "app-title", "Extreme Quantile Regression", tags$br(), "for Financial Time Series"),
  theme    = bs_theme(bootswatch = "flatly"),
  fillable = FALSE,
  header   = tags$style(HTML(paste0(SIM_CSS, "
    .methods table { border-collapse: collapse; width: 100%; font-size: .85rem; margin-bottom: 1.5rem; }
    .methods th, .methods td { border: 1px solid #dee2e6; padding: 4px 8px; vertical-align: top; }
    .methods th { background: #f8f9fa; }
    .methods { overflow-x: auto; }
    .app-title { display: inline-block; white-space: normal; line-height: 1.15; font-size: 1.05rem; }
    .navbar-brand { white-space: normal; margin-right: 1rem; }
    .navbar .nav-link { padding-left: .6rem; padding-right: .6rem; }
    /* Unterseiten (Pills): unausgewählt = umrahmte Schaltfläche, ausgewählt = gefüllt */
    .nav-pills { gap: .5rem; margin: .5rem 0 1rem 0; }
    .nav-pills .nav-link:not(.active) { border: 1.5px solid #adb5bd; background: #f8f9fa; color: #2c3e50; }
    .nav-pills .nav-link:not(.active):hover { border-color: #18bc9c; background: #e8f8f4; color: #18bc9c; }
    .nav-pills .nav-link.active { border: 1.5px solid #2c3e50; font-weight: 600; }
    /* Tabellen in Abschnitten über die volle Breite (1.1, 1.3, 1.5) */
    .sim-body table.table, .sim-body .shiny-html-output table { width: 100% !important; }
    /* 1.3: Statistik- und Testtabelle mit identischen Spaltenbreiten (erste Spalte 35 %, Indizes teilen den Rest) */
    .tbl-stat table { table-layout: fixed; width: 100% !important; }
    .tbl-stat table th:first-child, .tbl-stat table td:first-child { width: 35%; }
    .card { margin-bottom: 1rem; }
    .card .form-group { margin-bottom: .25rem; }
  "))),

  nav_panel("Übersicht", start_ui()),

  # 1 · Echte Daten verstehen: Welche Tail-Eigenschaften soll die Simulation treffen?
  nav_panel("1 · Daten verstehen", layout_sidebar(sidebar = data_sidebar, fillable = FALSE, data_main)),

  # 2 · Simulation bauen: Ist der DGP finanzmarkttypisch?
  nav_panel("2 · Simulation bauen", sim_ui_build()),

  # 3 · Methoden einstellen: Welche Hyperparameter fixiere ich?
  nav_panel("3 · Methoden einstellen",
            navset_pill(
              nav_panel("3.1 Methoden & Hyperparameter",
                        div(class = "methods", style = "max-width: 1300px; margin: auto; padding: 1rem;",
                            div(class = "alert alert-info",
                                "Working draft (German). Überblick über die Kandidatenmethoden. Hyperparameter-Tabelle: folgt."),
                            includeMarkdown("content/methods.md"),
                            katex_deps)),
              nav_panel("3.2–3.4 Penalisierung", pen_body()),
              nav_panel("3.5 Schwelle τ₀", thr_body()))),

  # 4 · Methoden vergleichen: Wer ist wann genauer und kalibriert?
  nav_panel("4 · Methoden vergleichen", sim_ui_compare()),

  # 5 · Verstehen, warum: Lernen die Methoden die richtige Struktur?
  nav_panel("5 · Verstehen, warum", sim_ui_explain()),

  # 6 · Auf echte Daten anwenden: Hält es ohne Oracle?
  nav_panel("6 · Echte Daten anwenden",
            placeholder("6 · Auf echte Daten anwenden – Hält es ohne Oracle?",
                        "Folgt: Verletzungsraten (Kupiec, Christoffersen), |Loss| mit Normalband, Tick-Loss gegen τ, VaR-Verlauf je Index.")),

  # 7 · Robustheit prüfen: Gilt es in Krisen und über Märkte hinweg?
  nav_panel("7 · Robustheit", sim_ui_robust()),

  nav_spacer(),
  nav_item(tags$a("GitHub", href = "https://github.com/beritvgl/master-dashboard", target = "_blank"))
)

# ---- Server ------------------------------------------------------------------
server <- function(input, output, session) {

  sim_server(input, output, session)   # Tab "Simulation" (sim_tab.R)

  n_idx  <- reactive(max(1, length(input$idx)))
  n_col  <- reactive(if (n_idx() == 1) 1 else 2)
  h_grid <- function(per_row = 240, min_h = 280) function() max(min_h, per_row * ceiling(n_idx() / n_col()))

  sel <- reactive({
    req(input$idx, input$dates)
    DAT |>
      filter(index %in% input$idx, date >= input$dates[1], date <= input$dates[2]) |>
      mutate(index = factor(index, levels = input$idx))
  })

  # mehrere Reihen untereinander stapeln (Spalte "series")
  stack_series <- function(d, sel_series) {
    labs <- unname(sapply(sel_series, series_label))
    bind_rows(lapply(sel_series, function(s) {
      out <- add_value(d, s)
      out$series <- series_label(s)
      out
    })) |>
      mutate(series = factor(series, levels = labs))
  }

  # ---- 1 Overview -------------------------------------------------------------
  output$tab_overview <- renderTable(OVERVIEW, striped = TRUE, hover = TRUE, width = "100%")

  # ---- 2 Time series ----------------------------------------------------------
  output$p_ts <- renderPlot({
    req(input$ts_series)
    d <- stack_series(sel(), input$ts_series)
    ggplot(d, aes(date, value)) +
      geom_line(linewidth = 0.25, colour = COL$line) +
      facet_grid(series ~ index, scales = "free_y") +          # Indizes nebeneinander, Serien untereinander
      labs(x = NULL, y = NULL) + THEME
  }, height = function() max(280, 190 * length(input$ts_series)))

  # ---- 3 Summary statistics + tests -------------------------------------------
  stat_split <- reactive({
    d  <- add_value(sel(), input$stats_series)
    sp <- split(d$value, d$index, drop = TRUE)
    sp[lengths(sp) > 30]
  })

  output$tab_stats <- renderTable({
    fmt_stats(sapply(stat_split(), summary_stats))
  }, striped = TRUE, hover = TRUE, align = "l", width = "100%")

  output$tests_ui <- renderUI({
    if (!isTRUE(input$tests)) return(NULL)
    tagList(h6(class = "mt-3", "Tests (statistic, p-value) – series: ", series_label(input$stats_series)),
            tableOutput("tab_tests"))
  })

  output$tab_tests <- renderTable({
    m <- sapply(stat_split(), run_tests)
    data.frame(Test = rownames(m), m, check.names = FALSE)
  }, striped = TRUE, hover = TRUE, align = "l", width = "100%")

  # ---- 4 ACF / PACF -----------------------------------------------------------
  output$p_acf <- renderPlot({
    req(input$acf_series)
    d  <- stack_series(sel(), input$acf_series)
    df <- d |>
      filter(is.finite(value)) |>
      group_by(index, series) |>
      group_modify(~ acf_df(.x$value, input$maxlag)) |>
      ungroup()
    ggplot(df, aes(lag, value)) +
      geom_hline(yintercept = 0, colour = COL$grey) +
      geom_hline(aes(yintercept =  ci), linetype = 2, colour = COL$ci) +
      geom_hline(aes(yintercept = -ci), linetype = 2, colour = COL$ci) +
      geom_segment(aes(xend = lag, yend = 0), colour = COL$line) +
      facet_grid(series + type ~ index) +                      # Indizes nebeneinander, Serie × (ACF/PACF) untereinander
      labs(x = "Lag", y = NULL) + THEME
  }, height = function() max(280, 150 * 2 * length(input$acf_series)))

  # ---- 5 Tails ----------------------------------------------------------------
  q_sel <- reactive(as.numeric(input$q))                 # selectInput liefert Text
  tail_list <- reactive({
    req(input$tail_input, input$q)
    d <- sel()
    d$x <- if (input$tail_input == "loss") -d$ret else -d$resid
    sp <- split(d, d$index, drop = TRUE)
    lapply(sp, function(z) {
      ok <- is.finite(z$x)
      x  <- z$x[ok]
      u  <- unname(quantile(x, q_sel()))
      list(x = x, date = z$date[ok], u = u, k = sum(x > u), hb = hill_bc(x))
    })
  })

  tail_bind <- function(f) {
    df <- bind_idx(tail_list(), f)
    df$index <- factor(df$index, levels = input$idx)
    df
  }
  vlines <- function(f) tail_bind(function(t) data.frame(v = f(t)))

  x_lab <- reactive(if (input$tail_input == "loss") "Loss L = −r (%)" else "Residual loss −z")

  output$tab_tail <- renderTable({
    tl <- tail_list()
    do.call(rbind, lapply(names(tl), function(nm) {
      t <- tl[[nm]]; k <- min(t$k, nrow(t$hb$path))
      data.frame(Index = nm,
                 `Threshold u` = sprintf("%.3f", t$u),
                 k = t$k,
                 `Hill γ(k)` = sprintf("%.3f", t$hb$path$Hill[k]),
                 `Bias-corr. γ(k)` = sprintf("%.3f", t$hb$path[["Bias-corrected"]][k]),
                 `θ (extremal index)` = sprintf("%.3f", ferro_segers(t$x, t$u)),
                 `ρ̂` = sprintf("%.2f", t$hb$rho),
                 `β̂` = sprintf("%.2f", t$hb$beta),
                 check.names = FALSE)
    }))
  }, striped = TRUE, hover = TRUE, align = "l", width = "100%")

  output$p_qq <- renderPlot({
    df <- tail_bind(function(t) data.frame(x = t$x))
    ggplot(df, aes(sample = x)) +
      stat_qq(size = 0.5, colour = COL$line) +
      stat_qq_line(colour = COL$accent) +
      facet_wrap(~index, nrow = 1, scales = "free") +
      labs(x = "Normal quantiles", y = x_lab()) + THEME
  }, height = 320)

  output$p_pqq <- renderPlot({
    df <- tail_bind(function(t) pareto_qq_df(t$x))
    vl <- vlines(function(t) -log(t$k / (sum(t$x > 0) + 1)))
    ggplot(df, aes(theo, emp)) +
      geom_point(size = 0.5, colour = COL$line) +
      geom_vline(data = vl, aes(xintercept = v), linetype = 2, colour = COL$accent) +
      facet_wrap(~index, nrow = 1, scales = "free") +
      labs(x = "−log(j / (n+1))", y = "log X(j)",
           caption = "Linear upper part ⇒ Pareto-type tail; slope ≈ γ. Dashed: chosen u.") + THEME
  }, height = 320)

  output$p_hill <- renderPlot({
    df <- tail_bind(function(t) t$hb$path) |>
      pivot_longer(c("Hill", "Bias-corrected"), names_to = "estimator", values_to = "gamma")
    vl <- vlines(function(t) t$k)
    ggplot(df, aes(k, gamma, colour = estimator)) +
      geom_line(linewidth = 0.5) +
      geom_vline(data = vl, aes(xintercept = v), linetype = 2, colour = COL$grey) +
      scale_colour_manual(values = c("Hill" = COL$line, "Bias-corrected" = COL$accent)) +
      coord_cartesian(ylim = c(0, 1)) +
      facet_wrap(~index, nrow = 1, scales = "free_x") +
      labs(x = "k (number of upper order statistics)", y = "γ̂", colour = NULL) + THEME
  }, height = 320)

  output$p_me <- renderPlot({
    df <- tail_bind(function(t) mean_excess_df(t$x))
    vl <- vlines(function(t) t$u)
    ggplot(df, aes(u, me)) +
      geom_ribbon(aes(ymin = me - 1.96 * se, ymax = me + 1.96 * se), fill = COL$ci, alpha = 0.2) +
      geom_line(colour = COL$line) +
      geom_vline(data = vl, aes(xintercept = v), linetype = 2, colour = COL$accent) +
      facet_wrap(~index, nrow = 1, scales = "free") +
      labs(x = "Threshold u", y = "Mean excess e(u)",
           caption = "Approx. linear above u ⇒ GPD plausible; positive slope ⇒ ξ > 0.") + THEME
  }, height = 320)

  output$p_exi <- renderPlot({
    df <- tail_bind(function(t) exi_df(t$x))
    ggplot(df, aes(q, theta)) +
      geom_hline(yintercept = 1, colour = COL$grey) +
      geom_line(colour = COL$line) + geom_point(size = 0.8, colour = COL$line) +
      geom_vline(xintercept = q_sel(), linetype = 2, colour = COL$accent) +
      coord_cartesian(ylim = c(0, 1.05)) +
      facet_wrap(~index, nrow = 1) +
      labs(x = "Threshold quantile", y = "θ̂",
           caption = "θ = 1: no clustering of extremes; θ < 1: extremes occur in clusters (mean cluster size 1/θ).") + THEME
  }, height = 320)

  roll_list <- reactive({
    req(input$exc_win, input$q)
    lapply(tail_list(), function(t) roll_gpd(t$x, t$date, q_sel(), input$exc_win))
  })

  # 1.11: eine Grafik, Indizes nebeneinander, darunter untereinander: Verluste mit Exceedances, σ, ξ, θ (gemeinsame Zeitachse)
  output$p_exc_par <- renderPlot({
    P <- c("Verlust L (rot: über u)", "Scale σ", "Shape ξ", "Extremal index θ")
    L  <- tail_bind(function(t) data.frame(date = t$date, x = t$x, exc = t$x > t$u))
    L$par <- factor(P[1], levels = P)
    vl <- vlines(function(t) t$u); vl$par <- factor(P[1], levels = P)
    df <- bind_idx(roll_list(), function(r) r)
    long <- NULL
    if (!is.null(df) && nrow(df) > 0) {
      df$index <- factor(df$index, levels = input$idx)
      long <- rbind(
        data.frame(index = df$index, date = df$date, par = P[2], value = df$scale, lo = df$scale - 1.96 * df$se_scale, hi = df$scale + 1.96 * df$se_scale),
        data.frame(index = df$index, date = df$date, par = P[3], value = df$shape, lo = df$shape - 1.96 * df$se_shape, hi = df$shape + 1.96 * df$se_shape),
        data.frame(index = df$index, date = df$date, par = P[4], value = df$theta, lo = NA_real_, hi = NA_real_))
      long$par <- factor(long$par, levels = P)
    }
    p <- ggplot(L, aes(date, x)) +
      geom_line(linewidth = 0.2, colour = COL$grey) +
      geom_point(data = subset(L, exc), size = 0.6, colour = COL$accent) +
      geom_hline(data = vl, aes(yintercept = v), linetype = 2, colour = COL$line)
    if (!is.null(long)) p <- p +
      geom_ribbon(data = long, aes(date, value, ymin = lo, ymax = hi), fill = COL$ci, alpha = 0.2, na.rm = TRUE) +
      geom_line(data = long, aes(date, value), colour = COL$line, na.rm = TRUE)
    p + facet_grid(par ~ index, scales = "free_y") + labs(x = NULL, y = NULL) + THEME
  }, height = 780)

  output$exc_interp <- renderUI({
    rl <- roll_list(); items <- list()
    for (nm in names(rl)) {
      r <- rl[[nm]]
      if (is.null(r) || nrow(r) < 5) next
      band  <- median(2 * 1.96 * r$se_shape)
      rng   <- diff(range(r$shape))
      i_max <- which.max(r$scale); i_min <- which.min(r$scale)
      th    <- r$theta[is.finite(r$theta)]
      txt <- sprintf(
        paste0("<b>%s</b> (median %d exceedances per window). ",
               "<b>ξ̂</b> ranges from %.2f to %.2f (typical 95%% band width %.2f): %s ",
               "<b>σ̂</b> varies by a factor of %.1f (maximum %s, minimum %s): %s"),
        nm, round(median(r$k)), min(r$shape), max(r$shape), band,
        if (rng <= 1.5 * band) "the variation stays within the estimation noise, so a constant ξ is plausible."
        else "the variation exceeds the estimation noise, so the tail shape itself may change over time.",
        max(r$scale) / min(r$scale), format(r$date[i_max], "%Y-%m"), format(r$date[i_min], "%Y-%m"),
        if (max(r$scale) / min(r$scale) > 1.5) "the tail scale is clearly time-varying, which supports a volatility filter (GARCH) or covariates."
        else "the tail scale is roughly constant over the sample.")
      if (length(th) > 3)
        txt <- paste0(txt, sprintf(
          " <b>θ̂</b> averages %.2f (range %.2f to %.2f, lowest in %s = strongest clustering); θ̂ is very noisy with this few exceedances, so read only large, persistent moves.",
          mean(th), min(th), max(th), format(r$date[which.min(r$theta)], "%Y-%m")))
      items[[length(items) + 1]] <- tags$li(HTML(txt))
    }
    if (!length(items)) return(p("Not enough exceedances per window (see note above the plot)."))
    tags$ul(items)
  })
}

shinyApp(ui, server)
