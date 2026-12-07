# =============================================================================
#  sim_tab.R – Tab "Simulation" (UI + Server). Liest data/simulation.rds
#  (erzeugt von scripts/03_simulation.R). Nur ggplot2/Base-R -> läuft in Shinylive.
#  Einbindung in app.R: siehe Kommentar ganz unten.
# =============================================================================

SIM <- tryCatch(readRDS("data/simulation.rds"), error = function(e) NULL)

REF   <- "GARCH-EVT"
PAL_M <- c(Oracle = "#000000", "GPD" = "#999999", "GARCH-EVT" = "#0072B2", "GARCH-EVT-L1" = "#56B4E9",
           "EXQAR" = "#E69F00", "EGAM (F_int)" = "#B8860B", "EGAM (F_int+F_ext)" = "#6A3D9A",
           "ERF (F_int)" = "#009E73", "ERF (F_int+F_ext)" = "#D55E00",
           "EQRN (F_int)" = "#CC79A7", "EQRN (F_int+F_ext)" = "#882255")
PAL_V <- c(vorn = "#1B9E77", gleichauf = "#7F8C8D", hinten = "#D95F02")

CASE_LAB <- c(a = "ρc = 0", b = "ρc = 0,5", c = "ρc 0,2 → 0,8 (Bruch)")
cell_lab <- function(id) {
  fixed <- c("T1-A" = "T1 · A: GARCH-t", "T1-B" = "T1 · B: GJR-skew-t", "T1-C" = "T1 · C: Regime",
             "T1-A-5000" = "T1 · A, n_train = 5000")
  ifelse(id %in% names(fixed), fixed[id],
         paste0("T2 · g ", ifelse(grepl("lin", id), "linear", "Schwelle"), " · ", CASE_LAB[sub(".*-", "", id)]))
}
verd <- function(lo, hi) ifelse(is.na(lo), NA_character_, ifelse(hi < 1, "vorn", ifelse(lo > 1, "hinten", "gleichauf")))
f2 <- function(x, d = 2) formatC(x, digits = d, format = "f", decimal.mark = ",")

if (!is.null(SIM)) {
  S_ALL <- SIM$summ
  S_ALL$exp   <- substr(S_ALL$cell, 1, 2)
  S_ALL$lab   <- cell_lab(S_ALL$cell)
  S_ALL$verd  <- verd(S_ALL$lo, S_ALL$hi)
  S_ALL$g     <- ifelse(grepl("lin", S_ALL$cell), "g linear", ifelse(grepl("thr", S_ALL$cell), "g Schwelle", NA))
  S_ALL$case  <- ifelse(S_ALL$exp == "T2", unname(CASE_LAB[sub(".*-", "", S_ALL$cell)]), NA)
  METHODS <- intersect(names(PAL_M)[-1], unique(S_ALL$method))
}

# ---- Layout-Bausteine -----------------------------------------------------------
SIM_CSS <- "
.sim-sec { border: 1px solid #dee2e6; border-left: 8px solid var(--c); border-radius: 6px; margin: 2.2rem 0; background: #fff;
           box-shadow: 0 1px 4px rgba(0,0,0,.06); }
.sim-head { padding: .8rem 1.1rem; background: #f6f8fa; border-bottom: 1px solid #dee2e6; display: flex; align-items: baseline; gap: .8rem; }
.sim-num  { font-size: 1.5rem; font-weight: 800; color: var(--c); }
.sim-title{ font-size: 1.2rem; font-weight: 700; }
.sim-body { padding: 1rem 1.1rem; }
.sim-deut { background: #fff8e6; border-left: 5px solid #f0ad4e; padding: .7rem 1rem; margin-top: 1rem; border-radius: 4px; }
.sim-deut h6 { margin: 0 0 .4rem 0; font-weight: 700; }
.sim-deut ul { margin-bottom: 0; }
.sim-read { color: #6c757d; font-size: .85rem; }
.sim-body table { font-size: .85rem; }
"
sec <- function(num, colour, title, ...) {
  div(class = "sim-sec", style = paste0("--c:", colour, ";"),
      div(class = "sim-head", span(class = "sim-num", num), span(class = "sim-title", title)),
      div(class = "sim-body", ...))
}
deut <- function(id) div(class = "sim-deut", h6("Deutung"), uiOutput(id))

# ---- UI ---------------------------------------------------------------------------
sim_ui <- function() {
  if (is.null(SIM))
    return(div(class = "p-4", h3("Simulation"),
               p(class = "text-muted", "Noch keine Ergebnisse. Lokal ausführen: source(\"scripts/03_simulation.R\"), ",
                 "danach die App neu exportieren.")))
  taus <- SIM$cfg$taus
  layout_sidebar(
    fillable = FALSE,
    sidebar = sidebar(
      width = 300,
      selectInput("sim_tau", "Quantilniveau τ", setNames(taus, paste0(100 * taus, " %")), selected = taus[2]),
      checkboxGroupInput("sim_methods", "Methoden", METHODS, selected = METHODS),
      selectInput("sim_cell", "Zeitverlauf: Zelle", setNames(SIM$cells, cell_lab(SIM$cells)), selected = "T1-A"),
      helpText("Ratio = Wurzel-MSE des log-Quantils relativ zu GARCH-EVT. ",
               "„vorn“ = 95-%-Bootstrap-Intervall liegt komplett unter 1, „hinten“ = komplett über 1.")
    ),
    tags$style(HTML(SIM_CSS)),

    sec("0", "#6c757d", "Versuchsaufbau",
        tableOutput("sim_design"),
        p(class = "sim-read", textOutput("sim_meta", inline = TRUE))),

    sec("1", "#8E44AD", "DGP-Validierung: treffen die simulierten Daten den S&P 500?",
        tableOutput("sim_valid"), deut("sim_d_valid")),

    sec("2", "#2980B9", "Zeitverlauf: Verluste, Exceedances und GPD-Parameter",
        plotOutput("sim_p_line", height = "620px"),
        p(class = "sim-read", "Rote Punkte: Verluste über dem wahren (Oracle-)VaR. ",
          "Skala σ und Form ξ beziehen sich auf die GPD über dem bedingten 90-%-Quantil; ",
          "Oracle-σ aus der Pareto-Näherung (inverse Hazard-Rate), Oracle-ξ = 1/ν. Beim Regime-DGP C sind Oracle-σ und -ξ nur näherungsweise definiert: ",
          "inverse Hazard-Rate der Mischverteilung beim bedingten 90-%-Quantil und deren Steigung (lokales ξ)."),
        deut("sim_d_line")),

    sec("3", "#16A085", "T1 · Genauigkeit (nur interne Information)",
        plotOutput("sim_p_t1", height = "520px"), tableOutput("sim_t_t1"), deut("sim_d_t1")),

    sec("4", "#C0392B", "Kalibrierung: Verletzungsraten und Backtests",
        plotOutput("sim_p_cal", height = "560px"),
        p(class = "sim-read", "Tabelle: mittlere Verletzungsrate | Anteil der Wiederholungen mit abgelehntem Christoffersen-CC-Test (5 %)."),
        tableOutput("sim_t_cal"), deut("sim_d_cal")),

    sec("5", "#D35400", "T2 · Genauigkeit (mit externen Kovariaten)",
        plotOutput("sim_p_t2", height = "560px"),
        h6("Signalstärke: Std(g/2) = Standardabweichung des Log-Volatilitäts-Einflusses der Kovariaten"),
        tableOutput("sim_t_sig"), tableOutput("sim_t_t2"), deut("sim_d_t2")),

    sec("6", "#2C3E50", "T2 · Variablenauswahl der L1-Methode",
        plotOutput("sim_p_sel", height = "460px"), deut("sim_d_sel"))
  )
}

# ---- Server -----------------------------------------------------------------------
sim_server <- function(input, output, session) {
  if (is.null(SIM)) return(invisible())
  tau_n <- reactive(as.numeric(input$sim_tau))
  S <- reactive({
    d <- S_ALL[abs(S_ALL$tau - tau_n()) < 1e-9, ]
    d[d$method %in% c(REF, input$sim_methods), ]
  })
  Sx <- reactive(S_ALL[abs(S_ALL$tau - tau_n()) < 1e-9, ])      # ungefiltert für Deutung
  ul <- function(x) tags$ul(lapply(x, function(s) tags$li(HTML(s))))

  wide <- function(d, f) {
    m <- intersect(names(PAL_M), unique(d$method)); cs <- unique(d$cell)
    out <- data.frame(Methode = m, check.names = FALSE)
    for (cc in cs) out[[cell_lab(cc)]] <- vapply(m, function(mm) {
      r <- d[d$cell == cc & d$method == mm, ]; if (nrow(r)) f(r[1, ]) else "–" }, "")
    out
  }

  acc_cell <- function(r) {
    if (!is.finite(r$ratio)) return(f2(r$rmse_abs, 3))
    sprintf("%s (%s)%s", f2(r$rmse_abs, 3), f2(r$ratio, 2),
            ifelse(is.na(r$verd), "", paste0(" ", c(vorn = "▲", gleichauf = "=", hinten = "▼")[r$verd])))
  }
  need_ratio <- function(d) shiny::validate(shiny::need(any(is.finite(d$ratio[d$method != REF])),
                                                        "Ratios und Konfidenzintervalle brauchen mindestens 5 Wiederholungen (N_REP)."))

  # ---- 0 Aufbau
  output$sim_design <- renderTable(data.frame(
    Methode = c("Unbedingte GPD", "GARCH-EVT", "GARCH-EVT-L1", "EXQAR", "EGAM (F_int)", "EGAM (F_int+F_ext)",
                "ERF (F_int)", "ERF (F_int+F_ext)", "EQRN"),
    Informationsmenge = c("keine", "F_int (eigene Verluste via AR-GARCH)", "F_int + F_ext (nur T2; Lasso auf GPD-/Vola-Skala)",
                          "F_int, linear", "Schwelle: F_int linear; GAM nur mit I1, I2, I3", "wie EGAM (F_int), plus alle X linear in σ (nur T2)",
                          "F_int", "F_int + F_ext (nur T2)", "wie ERF (falls berechnet), ξ variabel"),
    Vergleichbar = c("Referenz", "T1: alle; T2: nur mit F_int-Methoden", "T2: mit ERF und EGAM (F_int+F_ext)",
                     "T1: alle", "T1: alle (GAM sieht weniger Variablen)", "T2: mit GARCH-EVT-L1", "T1: alle", "T2: mit GARCH-EVT-L1", "wie ERF"),
    check.names = FALSE), striped = TRUE)
  output$sim_meta <- renderText(sprintf(
    "%d Wiederholungen je Zelle · n_test = %d · τ₀: ERF/EXQAR 0,8, GARCH-EVT 0,9 · erzeugt am %s · GBEX ist noch nicht enthalten.",
    SIM$cfg$n_rep, SIM$cfg$n_te, format(SIM$cfg$created)))

  # ---- 1 Validierung
  output$sim_valid <- renderTable({
    v <- SIM$valid
    data.frame(DGP = v$dgp, Statistik = v$statistic, Simulation = f2(v$sim, 3), `Ziel (S&P 500)` = f2(v$target, 3),
               check.names = FALSE)
  }, striped = TRUE)
  output$sim_d_valid <- renderUI({
    v <- SIM$valid; v$dev <- ifelse(grepl("Verletzung", v$statistic), abs(v$sim - v$target) / v$target, abs(v$sim - v$target) / abs(v$target))
    bad <- v[is.finite(v$dev) & v$dev > 0.3 & !grepl("kurtosis", v$statistic), ]
    miss <- v[!is.finite(v$sim), ]
    l <- c(if (nrow(bad)) sprintf("<b>DGP %s</b>: %s weicht um %.0f %% vom Ziel ab (%s statt %s). → Parameter nachziehen, bevor die Ergebnisse gedeutet werden.",
                                  bad$dgp, bad$statistic, 100 * bad$dev, f2(bad$sim, 3), f2(bad$target, 3))
           else "Alle Kennzahlen liegen innerhalb von 30 % um das Ziel. Die DGPs sind für den Vergleich brauchbar.",
           if (nrow(miss)) sprintf("%s (DGP %s) konnte nicht berechnet werden (z. B. exdex-Zugriff).", miss$statistic, miss$dgp),
           "Exzesskurtosis ist nur Info: bei Tail-Index α = 1/ξ &lt; 4 ist das 4. Moment unendlich, die Stichprobenkurtosis springt dann stark und ist kein verlässliches Ziel. Maßgeblich sind ξ, θ und Std.abw.",
           "Orakel-Verletzungsraten müssen dem nominalen Niveau entsprechen; sonst ist der wahre VaR falsch implementiert, nicht die Methoden.")
    ul(l)
  })

  # ---- 2 Zeitverlauf
  output$sim_p_line <- renderPlot({
    ln <- SIM$line[[input$sim_cell]]; f <- ln$f; L <- ln$L
    f <- f[f$series %in% c("Oracle", input$sim_methods), ]
    P1 <- sprintf("Verlust L und VaR (τ = %s)", f2(SIM$cfg$taus[2], 2))
    P2 <- "GPD-Skala σ (Schwelle: bedingtes 90 %-Quantil)"; P3 <- "GPD-Formparameter ξ"
    dl <- rbind(data.frame(panel = P1, t = f$t, value = f$q, series = f$series),
                data.frame(panel = P2, t = f$t, value = f$sc, series = f$series),
                data.frame(panel = P3, t = f$t, value = f$xi, series = f$series))
    dl <- dl[is.finite(dl$value), ]; dl$panel <- factor(dl$panel, levels = c(P1, P2, P3))
    orc <- f[f$series == "Oracle", ]; exc <- L[L$L > orc$q[match(L$t, orc$t)], ]
    d1 <- data.frame(panel = factor(P1, levels = levels(dl$panel)), t = L$t, L = L$L)
    ggplot() +
      geom_line(data = d1, aes(t, L), colour = "#9DB7D5", linewidth = 0.3) +
      geom_line(data = dl[dl$series != "GPD", ], aes(t, value, colour = series), linewidth = 0.5) +
      geom_line(data = dl[dl$series == "GPD", ], aes(t, value, colour = series), linewidth = 0.7, linetype = "dashed") +
      geom_point(data = transform(exc, panel = factor(P1, levels = levels(dl$panel))), aes(t, L), colour = "#E41A1C", size = 1.4) +
      scale_colour_manual(values = PAL_M, name = NULL) +
      facet_grid(panel ~ ., scales = "free_y") +
      labs(x = "Testtag", y = NULL, title = cell_lab(input$sim_cell),
           caption = "Hellblau: Verlust L · gestrichelt: unbedingte GPD (konstante Parameter, daher waagerecht)") + THEME
  })
  output$sim_d_line <- renderUI({
    ln <- SIM$line[[input$sim_cell]]; f <- ln$f; L <- ln$L
    orc <- f[f$series == "Oracle", ]; n_exc <- sum(L$L > orc$q[match(L$t, orc$t)])
    nom <- 1 - SIM$cfg$taus[2]
    l <- c(sprintf("Im Testfenster liegen <b>%d</b> Verluste über dem wahren VaR (erwartet bei τ = %s: etwa %.0f). Clustert das visuell, passt das zum Extremalindex θ &lt; 1.",
                   n_exc, f2(SIM$cfg$taus[2], 2), nom * nrow(L)),
           "<b>σ-Panel:</b> Folgt die Methode der schwarzen Oracle-Linie, bildet sie die zeitvariable Tailskala ab. Eine horizontale Linie (unbedingte GPD, EXQAR-ξ) heißt: Sie erkennt Krisenphasen nicht.",
           "<b>ξ-Panel:</b> Bei den GARCH-DGPs (A, B, T2) ist ξ konstant, eine flache Linie ist dort richtig und Schwanken ist Schätzrauschen. Nur bei C (Regime) variiert das wahre ξ, die Oracle-Linie ist dort aber nur eine Näherung.",
           "Springt eine Methode nach Exceedance-Clustern erst verzögert nach oben, reagiert sie auf Volatilität zu langsam (Rolling-/Lag-Merkmale statt Filter).")
    ul(l)
  })

  # ---- 3 T1 Genauigkeit
  ratio_plot <- function(d, facets) {
    d <- d[d$method != REF & is.finite(d$ratio), ]
    ggplot(d, aes(ratio, method, colour = verd)) +
      geom_vline(xintercept = 1, linetype = 2, colour = "grey40") +
      geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.4) +
      scale_x_log10() + scale_colour_manual(values = PAL_V, name = NULL, drop = FALSE) +
      facets + labs(x = "Ratio √MSE(log-Quantil) zu GARCH-EVT (log-Skala; < 1 = besser)", y = NULL) + THEME
  }
  output$sim_p_t1 <- renderPlot({
    d <- S(); d <- d[d$exp == "T1", ]; need_ratio(d)
    ratio_plot(d, facet_wrap(~lab, ncol = 2))
  })
  output$sim_t_t1 <- renderTable({
    d <- S(); d <- d[d$exp == "T1", ]
    wide(d, acc_cell)
  }, striped = TRUE)
  output$sim_d_t1 <- renderUI({
    d <- Sx(); d <- d[d$exp == "T1", ]; l <- character()
    best <- function(cc) { x <- d[d$cell == cc, ]; if (nrow(x)) x$method[which.min(x$rmse_abs)] else NA }
    vv   <- function(cc, m) { x <- d[d$cell == cc & d$method == m, ]; if (nrow(x)) x$verd else NA }
    ml   <- intersect(c("ERF (F_int)", "EGAM (F_int)", "EQRN (F_int)"), unique(d$method))
    l <- c(l, "Tabelle: absolute √MSE (Ratio zu GARCH-EVT); ▲ besser, = gleichauf, ▼ schlechter als GARCH-EVT (Bootstrap-Intervall).")
    if (!is.na(best("T1-A"))) l <- c(l, sprintf("<b>A (GARCH-DGP):</b> bestes RMSE: <b>%s</b>. %s", best("T1-A"),
                                                if (best("T1-A") == REF) "GARCH-EVT vorn ist hier erwartet (Heimvorteil) und sagt nichts über Überlegenheit." else
                                                  "Eine andere Methode schlägt GARCH-EVT auf dessen Heimat-DGP – ein starkes Ergebnis für diese Methode."))
    if (!is.na(best("T1-B"))) l <- c(l, sprintf("<b>B (GJR-skew-t):</b> bestes RMSE: <b>%s</b>. %s", best("T1-B"),
                                                if (best("T1-B") == REF) "GARCH-EVT bleibt trotz Asymmetrie vorn: die parametrische Struktur ist robust." else
                                                  "Der Heimvorteil schrumpft, sobald das GARCH-Modell falsch spezifiziert ist (hier ohne Leverage-Term gefittet)."))
    if (!is.na(best("T1-C"))) {
      mlv <- vapply(ml, function(m) isTRUE(vv("T1-C", m) == "vorn"), TRUE)
      l <- c(l, sprintf("<b>C (Regime, kein GARCH):</b> bestes RMSE: <b>%s</b>. %s", best("T1-C"),
                        if (any(mlv)) paste0(paste(ml[mlv], collapse = ", "), " schlägt GARCH-EVT außerhalb der GARCH-Familie: die ML-Methode erfasst Struktur, die GARCH nicht abbildet.")
                        else if (best("T1-C") == REF) "GARCH-EVT ist auch ohne Heimvorteil vorn – starkes Argument für die parametrische Variante."
                        else "Keine ML-Methode ist signifikant besser als GARCH-EVT; die Information in F_int reicht nicht zur Trennung."))
    }
    a2 <- d[d$cell == "T1-A" & d$method %in% ml, ]; a5 <- d[d$cell == "T1-A-5000" & d$method %in% ml, ]
    if (nrow(a2) && nrow(a5) && any(is.finite(a2$ratio)) && any(is.finite(a5$ratio))) {
      m <- intersect(a2$method, a5$method)[1]
      r2 <- a2$ratio[a2$method == m]; r5 <- a5$ratio[a5$method == m]
      l <- c(l, sprintf("<b>n_train 2000 → 5000 (%s):</b> Ratio %s → %s. %s", m, f2(r2), f2(r5),
                        if (r5 < r2 * 0.9) "Die Lücke zu GARCH-EVT schrumpft mit mehr Daten: das Problem ist die Stichprobengröße, nicht die Methode." else
                          "Die Lücke bleibt: sie liegt nicht an der Stichprobengröße."))
    }
    ex <- d[d$method == "EXQAR" & is.finite(d$ratio), ]
    if (nrow(ex)) l <- c(l, if (all(ex$verd == "hinten")) "<b>EXQAR</b> ist in allen T1-Zellen schlechter: lineare QAR auf Lags reicht für Tail-Quantile nicht." else
      "<b>EXQAR</b> ist nicht durchgängig schlechter als GARCH-EVT.")
    ul(l)
  })

  # ---- 4 Kalibrierung
  output$sim_p_cal <- renderPlot({
    d <- S(); nom <- 1 - tau_n()
    ggplot(d, aes(100 * viol, method, colour = method)) +
      geom_vline(xintercept = 100 * nom, linetype = 2, colour = "grey30") +
      geom_point(size = 2.2) + scale_colour_manual(values = PAL_M, guide = "none") +
      facet_wrap(~lab, ncol = 3) +
      labs(x = "Mittlere Verletzungsrate (%) – gestrichelt: nominal", y = NULL) + THEME
  })
  output$sim_t_cal <- renderTable(wide(S(), function(r) sprintf("%s %% | %.0f %%", f2(100 * r$viol, 2), 100 * r$cc_rej)), striped = TRUE)
  output$sim_d_cal <- renderUI({
    d <- Sx(); nom <- 1 - tau_n()
    d$dev <- d$viol / nom
    bad <- d[d$cc_rej > 0.2 | d$dev > 1.5 | d$dev < 0.5, ]
    l <- c("Kleiner RMSE bei falscher Verletzungsrate heißt: das Quantil ist verzerrt, nicht nur verrauscht.",
           if (nrow(bad)) sprintf("Auffällig (Rate &gt; 1,5× oder &lt; 0,5× nominal, oder CC-Ablehnung &gt; 20 %%): <b>%s</b> in %s (Rate %s %%, CC-Ablehnung %.0f %%).",
                                  bad$method, bad$lab, f2(100 * bad$viol, 2), 100 * bad$cc_rej)[seq_len(min(8, nrow(bad)))]
           else "Keine Methode fällt bei diesem τ auffällig aus der Kalibrierung.",
           if (tau_n() >= 0.995) "Bei τ = 99,5 % und 1000 Testtagen sind es nur etwa 5 erwartete Verletzungen; die Tests haben dort wenig Power.")
    ul(l)
  })

  # ---- 5 T2
  output$sim_p_t2 <- renderPlot({
    d <- S(); d <- d[d$exp == "T2", ]; need_ratio(d)
    ratio_plot(d, facet_grid(g ~ case))
  })
  output$sim_t_sig <- renderTable({
    s <- SIM$signal; data.frame(Zelle = cell_lab(s$cell), `Std(g/2)` = f2(s$sd_g_half, 3), check.names = FALSE)
  }, striped = TRUE)
  output$sim_t_t2 <- renderTable({
    d <- S(); d <- d[d$exp == "T2", ]
    wide(d, acc_cell)
  }, striped = TRUE)
  output$sim_d_t2 <- renderUI({
    d <- Sx(); d <- d[d$exp == "T2", ]; l <- character()
    if (!nrow(d)) return(NULL)
    ext <- intersect(c("GARCH-EVT-L1", "ERF (F_int+F_ext)", "EGAM (F_int+F_ext)", "EQRN (F_int+F_ext)"), unique(d$method))
    gain <- d[which(d$method %in% ext & d$verd %in% "vorn"), ]
    l <- c(l, if (nrow(gain)) sprintf("Mit externen Kovariaten <b>vorn</b> gegenüber GARCH-EVT: %s.",
                                      paste(unique(paste0(gain$method, " (", gain$g, ", ", gain$case, ")")), collapse = "; "))
           else "Keine Methode mit F_ext ist signifikant besser als GARCH-EVT. Zuerst die Signalstärke Std(g/2) prüfen; ist sie klein, trägt F_ext schlicht zu wenig Information.")
    for (g in unique(na.omit(d$g))) {
      x <- d[d$g == g & d$method %in% c("ERF (F_int+F_ext)", "GARCH-EVT-L1") & is.finite(d$ratio), ]
      if (nrow(x)) {
        bm <- tapply(x$ratio, x$method, mean)
        l <- c(l, sprintf("<b>%s:</b> mittleres Ratio – %s. %s", g, paste(sprintf("%s %s", names(bm), f2(bm)), collapse = ", "),
                          if (g == "g Schwelle" && isTRUE(bm["ERF (F_int+F_ext)"] < bm["GARCH-EVT-L1"])) "ERF liegt bei der Schwellen-Funktion vor L1: der Vorteil kommt von der Nichtlinearität (Heimvorteil der ML-Methode)."
                          else if (g == "g linear" && isTRUE(bm["GARCH-EVT-L1"] < bm["ERF (F_int+F_ext)"])) "L1 liegt bei linearem g vor ERF: derselbe Effekt in die andere Richtung (Heimvorteil der linearen Methode)."
                          else "Kein klares Muster zwischen linear und nichtlinear."))
      }
    }
    r <- d[d$method == "ERF (F_int+F_ext)" & is.finite(d$ratio), ]
    if (nrow(r)) {
      m <- tapply(r$ratio, r$case, mean)
      if (all(c(CASE_LAB[["a"]], CASE_LAB[["b"]]) %in% names(m)) && m[[CASE_LAB[["b"]]]] > m[[CASE_LAB[["a"]]]] * 1.1)
        l <- c(l, "Bei höherer Kovariaten-Korrelation (ρc = 0,5) wird ERF schlechter: die Auswahl relevanter Variablen wird unter Multikollinearität instabil.")
      if (all(c(CASE_LAB[["a"]], CASE_LAB[["c"]]) %in% names(m)) && m[[CASE_LAB[["c"]]]] > m[[CASE_LAB[["a"]]]] * 1.1)
        l <- c(l, "Nach dem Strukturbruch (ρc 0,2 → 0,8) verschlechtert sich ERF: die Methode ist nicht robust gegenüber veränderter Kovariatenstruktur.")
    }
    ul(l)
  })

  # ---- 6 Variablenauswahl
  output$sim_p_sel <- renderPlot({
    s <- SIM$sel; if (is.null(s)) return(NULL)
    s$var <- factor(s$var, levels = paste0("X", 1:16))
    s$typ <- ifelse(s$var %in% c("X1", "X2"), "relevant (in g)", ifelse(s$var %in% paste0("X", 3:6), "korreliert, ohne Einfluss", "reines Rauschen"))
    s$g <- ifelse(grepl("lin", s$cell), "g linear", "g Schwelle"); s$case <- CASE_LAB[sub(".*-", "", s$cell)]
    ggplot(s, aes(var, 100 * freq, fill = typ)) + geom_col() +
      scale_fill_manual(values = c("relevant (in g)" = "#1B9E77", "korreliert, ohne Einfluss" = "#E6AB02", "reines Rauschen" = "grey60"), name = NULL) +
      facet_grid(g ~ case) + labs(x = NULL, y = "Auswahlhäufigkeit (% der Wiederholungen)") + THEME
  })
  output$sim_d_sel <- renderUI({
    s <- SIM$sel; if (is.null(s)) return(ul("Keine Auswahldaten (GARCH-EVT-L1 nicht gelaufen)."))
    rel <- mean(s$freq[s$var %in% c("X1", "X2")]); noi <- mean(s$freq[s$var %in% paste0("X", 7:16)])
    cor <- mean(s$freq[s$var %in% paste0("X", 3:6)])
    ul(c(sprintf("Mittlere Auswahlhäufigkeit: relevante X1/X2 <b>%.0f %%</b>, korrelierte ohne Einfluss X3–X6 <b>%.0f %%</b>, Rauschen X7–X16 <b>%.0f %%</b>.", 100 * rel, 100 * cor, 100 * noi),
         if (rel > 0.8 && noi < 0.3) "Das Lasso trennt Signal von Rauschen sauber."
         else if (noi >= 0.3) "Das Lasso wählt viele Rauschvariablen: Overfitting bzw. zu schwache Strafe (lambda.min statt 1se)."
         else "Das Lasso findet die relevanten Variablen nicht zuverlässig: das Signal ist zu schwach oder g ist nichtlinear (Schwellen-Funktion).",
         if (cor > rel * 0.7) "Korrelierte, aber irrelevante Variablen werden fast so oft gewählt wie die relevanten: typisches Multikollinearitätsproblem."))
  })
}

# =============================================================================
#  Einbindung in app.R (3 Änderungen):
#   1) nach source("helpers.R"):            source("sim_tab.R", local = TRUE)
#   2) Platzhalter-Tab ersetzen durch:      nav_panel("Simulation", sim_ui()),
#   3) am Anfang von server():              sim_server(input, output, session)
# =============================================================================
