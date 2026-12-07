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
source("sim_tab.R", local = TRUE)

DB   <- readRDS("data/indices.rds")
META <- DB$meta
DAT  <- DB$data

SERIES_STAT <- SERIES[SERIES != "price"]   # ohne Preis (nicht stationär)

OVERVIEW <- DAT |>
  group_by(index) |>
  summarise(Start = format(min(date)), End = format(max(date)), n = n(), .groups = "drop") |>
  right_join(META, by = "index") |>
  transmute(Index = index, Ticker = ticker, Country = country, Group = group, Start, End, n)

PLOTS <- c("1 · Data overview"      = "overview",
           "2 · Time series"        = "ts",
           "3 · Summary statistics" = "stats",
           "4 · ACF / PACF"         = "acf",
           "5a · Normal QQ"         = "qq",
           "5b · Pareto QQ"         = "pqq",
           "5c · Tail index (Hill)" = "hill",
           "5d · Mean excess"       = "me",
           "5e · Extremal index"    = "exi",
           "5f · Exceedances"       = "exc")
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

# Karte mit Titel, optionaler Steuerleiste und Inhalt
section <- function(title, controls = NULL, ...) {
  card(full_screen = TRUE,
       card_header(title),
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
    "1 · Data overview", NULL,
    tableOutput("tab_overview"),
    p(class = "text-muted small", "Source: Yahoo Finance (adjusted close), local currency, daily.")
  )),

  show_if("ts", section(
    "2 · Time series",
    ctrl(selectizeInput("ts_series", "Series", SERIES, selected = c("price", "ret"),
                        multiple = TRUE, options = list(plugins = list("remove_button")))),
    plotOutput("p_ts", height = "auto")
  )),

  show_if("stats", section(
    "3 · Summary statistics",
    tagList(
      ctrl(selectInput("stats_series", "Series", SERIES_STAT, selected = "ret")),
      ctrl(input_switch("tests", "Show tests", value = TRUE))
    ),
    tableOutput("tab_stats"),
    uiOutput("tests_ui")
  )),

  show_if("acf", section(
    "4 · ACF / PACF",
    tagList(
      ctrl(selectizeInput("acf_series", "Series", SERIES_STAT, selected = c("ret", "abs"),
                          multiple = TRUE, options = list(plugins = list("remove_button")))),
      ctrl(sliderInput("maxlag", "Max. lag", min = 5, max = 100, value = 30, step = 5))
    ),
    plotOutput("p_acf", height = "auto")
  )),

  # Tail-Einstellungen gelten für alle Plots 5a–5f
  show_if(TAIL_PLOTS, section(
    "5 · Tails – settings & summary",
    tagList(
      ctrl(radioButtons("tail_input", "Tail input",
                        c("Losses L = −r" = "loss", "Residual losses −z (GJR-GARCH)" = "resid"))),
      ctrl(sliderInput("q", "Threshold u = quantile", min = 0.80, max = 0.995, value = 0.95, step = 0.005))
    ),
    tableOutput("tab_tail"),
    p(class = "text-muted small",
      "γ = extreme value index (Hill / reduced-bias Hill, Caeiro–Gomes–Pestana 2005), ",
      "θ = extremal index (Ferro–Segers intervals estimator), k = number of exceedances over u. ",
      "GARCH residuals are fitted on the full sample (in-sample filter).")
  )),
  show_if("qq",   section("5a · Normal QQ plot",                NULL, plotOutput("p_qq",   height = "auto"))),
  show_if("pqq",  section("5b · Pareto quantile plot",          NULL, plotOutput("p_pqq",  height = "auto"))),
  show_if("hill", section("5c · Tail index (Hill plot)",        NULL, plotOutput("p_hill", height = "auto"))),
  show_if("me",   section("5d · Mean excess plot",              NULL, plotOutput("p_me",   height = "auto"))),
  show_if("exi",  section("5e · Extremal index over threshold", NULL, plotOutput("p_exi",  height = "auto"))),
  show_if("exc",  section(
    "5f · Exceedances over u",
    ctrl(sliderInput("exc_win", "Rolling window (trading days)", min = 500, max = 3000, value = 1250, step = 250)),
    plotOutput("p_exc", height = "auto"),
    h6(class = "mt-3", "Rolling GPD scale σ, shape ξ and extremal index θ"),
    plotOutput("p_exc_par", height = "auto"),
    p(class = "text-muted small",
      "Method: in each window the threshold is the q-quantile of the window (q = slider above); GPD fitted to the exceedances by maximum likelihood ",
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
  title    = "Extreme Quantile Regression for Financial Time Series",
  theme    = bs_theme(bootswatch = "flatly"),
  fillable = FALSE,
  header   = tags$style(HTML("
    .methods table { border-collapse: collapse; width: 100%; font-size: .85rem; margin-bottom: 1.5rem; }
    .methods th, .methods td { border: 1px solid #dee2e6; padding: 4px 8px; vertical-align: top; }
    .methods th { background: #f8f9fa; }
    .methods { overflow-x: auto; }
    .card { margin-bottom: 1rem; }
    .card .form-group { margin-bottom: .25rem; }
  ")),

  nav_panel("Data", layout_sidebar(sidebar = data_sidebar, fillable = FALSE, data_main)),

  nav_panel("Methods",
            div(class = "methods", style = "max-width: 1300px; margin: auto; padding: 1rem;",
                div(class = "alert alert-info",
                    "Working draft (German). Overview of the candidate methods for extreme quantile regression."),
                includeMarkdown("content/methods.md"),
                katex_deps)),

  nav_panel("Simulation", sim_ui()),

  nav_panel("Empirical Study",
            placeholder("Empirical Study", "Coming soon: VaR forecasts and backtests on the index data.")),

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
  output$tab_overview <- renderTable(OVERVIEW, striped = TRUE, hover = TRUE)

  # ---- 2 Time series ----------------------------------------------------------
  output$p_ts <- renderPlot({
    req(input$ts_series)
    d <- stack_series(sel(), input$ts_series)
    ggplot(d, aes(date, value)) +
      geom_line(linewidth = 0.25, colour = COL$line) +
      facet_wrap(vars(index, series), ncol = length(input$ts_series), scales = "free_y") +
      labs(x = NULL, y = NULL) + THEME
  }, height = function() max(280, 200 * n_idx()))

  # ---- 3 Summary statistics + tests -------------------------------------------
  stat_split <- reactive({
    d  <- add_value(sel(), input$stats_series)
    sp <- split(d$value, d$index, drop = TRUE)
    sp[lengths(sp) > 30]
  })

  output$tab_stats <- renderTable({
    fmt_stats(sapply(stat_split(), summary_stats))
  }, striped = TRUE, hover = TRUE, align = "l")

  output$tests_ui <- renderUI({
    if (!isTRUE(input$tests)) return(NULL)
    tagList(h6(class = "mt-3", "Tests (statistic, p-value) – series: ", series_label(input$stats_series)),
            tableOutput("tab_tests"))
  })

  output$tab_tests <- renderTable({
    m <- sapply(stat_split(), run_tests)
    data.frame(Test = rownames(m), m, check.names = FALSE)
  }, striped = TRUE, hover = TRUE, align = "l")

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
      facet_grid(index ~ series + type) +
      labs(x = "Lag", y = NULL) + THEME
  }, height = function() max(280, 200 * n_idx()))

  # ---- 5 Tails ----------------------------------------------------------------
  tail_list <- reactive({
    req(input$tail_input, input$q)
    d <- sel()
    d$x <- if (input$tail_input == "loss") -d$ret else -d$resid
    sp <- split(d, d$index, drop = TRUE)
    lapply(sp, function(z) {
      ok <- is.finite(z$x)
      x  <- z$x[ok]
      u  <- unname(quantile(x, input$q))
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
  }, striped = TRUE, hover = TRUE, align = "l")

  output$p_qq <- renderPlot({
    df <- tail_bind(function(t) data.frame(x = t$x))
    ggplot(df, aes(sample = x)) +
      stat_qq(size = 0.5, colour = COL$line) +
      stat_qq_line(colour = COL$accent) +
      facet_wrap(~index, ncol = n_col(), scales = "free") +
      labs(x = "Normal quantiles", y = x_lab()) + THEME
  }, height = h_grid())

  output$p_pqq <- renderPlot({
    df <- tail_bind(function(t) pareto_qq_df(t$x))
    vl <- vlines(function(t) -log(t$k / (sum(t$x > 0) + 1)))
    ggplot(df, aes(theo, emp)) +
      geom_point(size = 0.5, colour = COL$line) +
      geom_vline(data = vl, aes(xintercept = v), linetype = 2, colour = COL$accent) +
      facet_wrap(~index, ncol = n_col(), scales = "free") +
      labs(x = "−log(j / (n+1))", y = "log X(j)",
           caption = "Linear upper part ⇒ Pareto-type tail; slope ≈ γ. Dashed: chosen u.") + THEME
  }, height = h_grid())

  output$p_hill <- renderPlot({
    df <- tail_bind(function(t) t$hb$path) |>
      pivot_longer(c("Hill", "Bias-corrected"), names_to = "estimator", values_to = "gamma")
    vl <- vlines(function(t) t$k)
    ggplot(df, aes(k, gamma, colour = estimator)) +
      geom_line(linewidth = 0.5) +
      geom_vline(data = vl, aes(xintercept = v), linetype = 2, colour = COL$grey) +
      scale_colour_manual(values = c("Hill" = COL$line, "Bias-corrected" = COL$accent)) +
      coord_cartesian(ylim = c(0, 1)) +
      facet_wrap(~index, ncol = n_col(), scales = "free_x") +
      labs(x = "k (number of upper order statistics)", y = "γ̂", colour = NULL) + THEME
  }, height = h_grid())

  output$p_me <- renderPlot({
    df <- tail_bind(function(t) mean_excess_df(t$x))
    vl <- vlines(function(t) t$u)
    ggplot(df, aes(u, me)) +
      geom_ribbon(aes(ymin = me - 1.96 * se, ymax = me + 1.96 * se), fill = COL$ci, alpha = 0.2) +
      geom_line(colour = COL$line) +
      geom_vline(data = vl, aes(xintercept = v), linetype = 2, colour = COL$accent) +
      facet_wrap(~index, ncol = n_col(), scales = "free") +
      labs(x = "Threshold u", y = "Mean excess e(u)",
           caption = "Approx. linear above u ⇒ GPD plausible; positive slope ⇒ ξ > 0.") + THEME
  }, height = h_grid())

  output$p_exi <- renderPlot({
    df <- tail_bind(function(t) exi_df(t$x))
    ggplot(df, aes(q, theta)) +
      geom_hline(yintercept = 1, colour = COL$grey) +
      geom_line(colour = COL$line) + geom_point(size = 0.8, colour = COL$line) +
      geom_vline(xintercept = input$q, linetype = 2, colour = COL$accent) +
      coord_cartesian(ylim = c(0, 1.05)) +
      facet_wrap(~index, ncol = n_col()) +
      labs(x = "Threshold quantile", y = "θ̂",
           caption = "θ = 1: no clustering of extremes; θ < 1: extremes occur in clusters (mean cluster size 1/θ).") + THEME
  }, height = h_grid())

  roll_list <- reactive({
    req(input$exc_win, input$q)
    lapply(tail_list(), function(t) roll_gpd(t$x, t$date, input$q, input$exc_win))
  })

  output$p_exc_par <- renderPlot({
    df <- bind_idx(roll_list(), function(r) r)
    shiny::validate(shiny::need(!is.null(df) && nrow(df) > 0,
                                "Too few exceedances per window: lower the threshold quantile q, enlarge the window or widen the period."))
    df$index <- factor(df$index, levels = input$idx)
    P <- c("Scale σ", "Shape ξ", "Extremal index θ")
    long <- rbind(
      data.frame(index = df$index, date = df$date, par = P[1], value = df$scale,
                 lo = df$scale - 1.96 * df$se_scale, hi = df$scale + 1.96 * df$se_scale),
      data.frame(index = df$index, date = df$date, par = P[2], value = df$shape,
                 lo = df$shape - 1.96 * df$se_shape, hi = df$shape + 1.96 * df$se_shape),
      data.frame(index = df$index, date = df$date, par = P[3], value = df$theta, lo = NA_real_, hi = NA_real_))
    long$par <- factor(long$par, levels = P)
    ggplot(long, aes(date, value)) +
      geom_ribbon(aes(ymin = lo, ymax = hi), fill = COL$ci, alpha = 0.2, na.rm = TRUE) +
      geom_line(colour = COL$line, na.rm = TRUE) +
      facet_grid(par ~ index, scales = "free_y") +       # Parameter untereinander, je Index eine Spalte
      labs(x = NULL, y = NULL) + THEME
  }, height = 640)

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

  output$p_exc <- renderPlot({
    df <- tail_bind(function(t) data.frame(date = t$date, x = t$x, exc = t$x > t$u))
    vl <- vlines(function(t) t$u)
    ggplot(df, aes(date, x)) +
      geom_line(linewidth = 0.2, colour = COL$grey) +
      geom_point(data = subset(df, exc), size = 0.6, colour = COL$accent) +
      geom_hline(data = vl, aes(yintercept = v), linetype = 2, colour = COL$line) +
      facet_wrap(~index, ncol = 1, scales = "free_y") +
      labs(x = NULL, y = x_lab()) + THEME
  }, height = function() max(260, 200 * n_idx()))
}

shinyApp(ui, server)
