# =============================================================================
#  sim_tab.R – Tab "Simulation" (UI + Server), Version 2
#  Liest data/simulation.rds (erzeugt von scripts/03_simulation.R). Nur ggplot2 / Base-R -> Shinylive-tauglich.
#  Aufbau: Pills "Setup & Validierung" | "T1 · intern" | "T2 · extern".
#  In T1/T2: Abschnitte als Zeilen, Varianten (DGP bzw. Korrelationsfall) nebeneinander.
#  Einbindung in app.R: siehe Kommentar ganz unten.
# =============================================================================

SIM <- tryCatch(readRDS("data/simulation.rds"), error = function(e) NULL)

PAL_M <- c(Oracle = "#000000", "GPD" = "#999999", "GARCH-EVT" = "#0072B2", "GARCH-EVT-L1" = "#56B4E9",
           "EXQAR" = "#E69F00", "EGAM (F_int)" = "#B8860B", "EGAM (F_int+F_ext)" = "#6A3D9A",
           "ERF (F_int)" = "#009E73", "ERF (F_int+F_ext)" = "#D55E00",
           "EQRN (F_int)" = "#CC79A7", "EQRN (F_int+F_ext)" = "#882255")
PAL_V <- c(vorn = "#1B9E77", gleichauf = "#7F8C8D", hinten = "#D95F02")
PAL_T <- c("intern (I)" = "#4C78A8", "relevant" = "#1B9E77", "korreliert, irrelevant" = "#E6AB02", "Rauschen" = "grey60")

CASE_LAB <- c(a = "ρc = 0", b = "ρc = 0,5", c = "ρc 0,2 → 0,8 (Bruch)")
KEYS     <- list(t1 = c("A", "B", "C"), t2 = c("a", "b", "c"))
KEY_LAB  <- list(t1 = c(A = "A · GARCH-t", B = "B · GJR-skew-t", C = "C · Regime (Markov)"),
                 t2 = c(a = "Fall a · ρc = 0", b = "Fall b · ρc = 0,5", c = "Fall c · Bruch ρc 0,2 → 0,8"))
cell_of <- function(tab, key, g = "lin") if (tab == "t1") paste0("T1-", key) else paste0("T2-", g, "-", key)
cell_lab <- function(id) {
  fixed <- c("T1-A" = "A: GARCH-t", "T1-B" = "B: GJR-skew-t", "T1-C" = "C: Regime", "T1-A-5000" = "A, n_train = 5000")
  ifelse(id %in% names(fixed), fixed[id], paste0("T2 ", ifelse(grepl("lin", id), "lin", "thr"), " ", sub(".*-", "", id)))
}
verd <- function(lo, hi) ifelse(is.na(lo), NA_character_, ifelse(hi < 1, "vorn", ifelse(lo > 1, "hinten", "gleichauf")))
f2   <- function(x, d = 2) formatC(x, digits = d, format = "f", decimal.mark = ",")
fm   <- function(x, d = 2) gsub(",", "{,}", f2(x, d), fixed = TRUE)      # Dezimalkomma in KaTeX ohne Leerraum
type_var <- function(v) ifelse(grepl("^I", v), "intern (I)", ifelse(v %in% c("X1", "X2"), "relevant",
                                                                    ifelse(v %in% paste0("X", 3:6), "korreliert, irrelevant", "Rauschen")))

if (!is.null(SIM)) {
  S_ALL <- SIM$summ
  if (is.null(S_ALL$ref)) S_ALL$ref <- "GARCH-EVT"
  S_ALL$exp  <- substr(S_ALL$cell, 1, 2)
  S_ALL$verd <- verd(S_ALL$lo, S_ALL$hi)
  METH <- list(t1 = intersect(names(PAL_M)[-1], unique(S_ALL$method[S_ALL$exp == "T1"])),
               t2 = intersect(names(PAL_M)[-1], unique(S_ALL$method[S_ALL$exp == "T2"])))
  DEF  <- list(t1 = c("GPD", "GARCH-EVT", "ERF (F_int)"),
               t2 = c("GPD", "GARCH-EVT", "GARCH-EVT-L1", "ERF (F_int+F_ext)"))
  IMP_M <- list(t1 = intersect(c("ERF (F_int)", "EGAM (F_int)", "EXQAR"), unique(SIM$imp$method)),
                t2 = intersect(c("ERF (F_int+F_ext)", "EGAM (F_int+F_ext)", "ERF (F_int)", "EGAM (F_int)", "EXQAR"), unique(SIM$imp$method)))
  P_ <- SIM$cfg$params
}

# ---- Layout-Bausteine -----------------------------------------------------------
SIM_CSS <- "
.sim-sec { border: 1px solid #dee2e6; border-left: 8px solid var(--c); border-radius: 6px; margin: 1.6rem 0; background: #fff;
           box-shadow: 0 1px 4px rgba(0,0,0,.06); }
.sim-head { padding: .6rem 1.1rem; background: #f6f8fa; border-bottom: 1px solid #dee2e6; display: flex; align-items: baseline; gap: .8rem; }
.sim-num  { font-size: 1.3rem; font-weight: 800; color: var(--c); }
.sim-title{ font-size: 1.1rem; font-weight: 700; }
.sim-body { padding: .8rem 1.1rem; }
.sim-deut { background: #fff8e6; border-left: 5px solid #f0ad4e; padding: .6rem 1rem; margin-top: .8rem; border-radius: 4px; }
.sim-deut h6 { margin: 0 0 .3rem 0; font-weight: 700; }
.sim-deut ul { margin-bottom: 0; }
.sim-read { color: #6c757d; font-size: .82rem; }
.sim-body table { font-size: .8rem; }
.sim-ctl { background: #f6f8fa; border: 1px solid #dee2e6; border-radius: 6px; padding: .6rem 1rem .2rem 1rem; margin: .8rem 0; }
.sim-var { font-weight: 700; margin-bottom: .3rem; border-bottom: 2px solid #dee2e6; }
.sim-eq  { font-size: .88rem; overflow-x: auto; }
.sim-eq .sim-line { margin: 0; }
.sim-eq .katex-display { margin: .25em 0; }
.sim-eq .katex { font-size: 1em; }
.sim-test { background: #eef5ff; border-radius: 4px; padding: .4rem .7rem; font-size: .82rem; margin-top: .4rem; }
details.sim-fold { border: 1px dashed #adb5bd; border-radius: 6px; padding: .5rem .9rem; margin: 1rem 0; }
details.sim-fold summary { cursor: pointer; font-weight: 600; }
pre.sim-tree { font-size: .68rem; max-height: 260px; overflow: auto; }
"
sec <- function(num, colour, title, ...) {
  div(class = "sim-sec", style = paste0("--c:", colour, ";"),
      div(class = "sim-head", span(class = "sim-num", num), span(class = "sim-title", title)),
      div(class = "sim-body", ...))
}
deut <- function(id) div(class = "sim-deut", h6("Deutung"), uiOutput(id))
oid  <- function(kind, tab, key) paste0("o_", kind, "_", tab, "_", key)
cols3 <- function(tab, f) {                        # drei Varianten nebeneinander; f(key) liefert den Inhalt je Variante
  do.call(layout_columns, c(list(col_widths = c(4, 4, 4), fill = FALSE),
                            lapply(KEYS[[tab]], function(k) div(div(class = "sim-var", KEY_LAB[[tab]][[k]]), f(k)))))
}

# ---- Gleichungen je Variante ------------------------------------------------------
eq_html <- function(tab, key, g) {
  PP <- P_; D <- function(x) tags$p(class = "sim-line", HTML(paste0("$$", x, "$$")))
  if (tab == "t1" && key == "A") {
    a <- PP$A
    eqs <- c("L_t=\\mu+\\phi L_{t-1}+\\sigma_t z_t", "\\sigma_t^2=\\omega+\\alpha\\varepsilon_{t-1}^2+\\beta\\sigma_{t-1}^2",
             sprintf("z_t\\sim t_{%s}\\ \\text{(standardisiert)}", fm(a$nu, 1)),
             sprintf("\\mu=%s,\\ \\phi=%s,\\ \\omega=%s,\\ \\alpha=%s,\\ \\beta=%s", fm(a$mu, 2), fm(a$phi, 2), fm(a$omega, 3), fm(a$alpha, 2), fm(a$beta, 2)))
    qq <- "Oracle: $q_\\tau=\\mu_t+\\sigma_t\\,q^{z}_\\tau$, wahres $\\xi=1/\\nu$ konstant."
    tt <- sprintf("Heimspiel für GARCH-EVT (gleiche Struktur). Prüft, ob ML-Methoden ohne Strukturwissen mithalten. ξ = 1/ν = %s konstant.", f2(1 / a$nu, 2))
  } else if (tab == "t1" && key == "B") {
    a <- PP$B
    eqs <- c("L_t=\\mu+\\phi L_{t-1}+\\sigma_t z_t", "\\sigma_t^2=\\omega+(\\alpha+\\gamma\\,\\mathbb 1\\{\\varepsilon_{t-1}>0\\})\\varepsilon_{t-1}^2+\\beta\\sigma_{t-1}^2",
             sprintf("z_t\\sim \\text{skew-}t_{%s},\\ \\text{Schiefe }%s", fm(a$nu, 0), fm(a$skew, 1)),
             sprintf("\\alpha=%s,\\ \\gamma=%s,\\ \\beta=%s", fm(a$alpha, 2), fm(a$gamma, 2), fm(a$beta, 3)))
    qq <- "Oracle: $q_\\tau=\\mu_t+\\sigma_t\\,q^{z}_\\tau$ mit schiefer Quantilfunktion."
    tt <- "Fehlspezifikation: GARCH-EVT schätzt ein symmetrisches sGARCH ohne Leverage-Term. Prüft, wie viel der Heimvorteil bei falschem Modell schrumpft."
  } else if (tab == "t1" && key == "C") {
    a <- PP$C
    eqs <- c("L_t=\\mu_{S_t}+\\sigma_{S_t}\\,z_t", "z_t\\sim t_{\\nu_{S_t}},\\quad S_t\\in\\{1,2\\}\\ \\text{Markov-Kette}",
             sprintf("\\sigma=(%s;\\,%s),\\ \\nu=(%s;\\,%s)", fm(a$sig[1], 2), fm(a$sig[2], 2), fm(a$nu[1], 1), fm(a$nu[2], 1)),
             sprintf("p_{11}=%s,\\ p_{22}=%s", fm(a$p11, 3), fm(a$p22, 3)))
    qq <- "Oracle: Quantil der Mischverteilung mit Hamilton-Filter $P(S_t\\mid L_{1:t-1})$; das wahre ξ <b>variiert</b> (nur näherungsweise)."
    tt <- "Kein GARCH: Volatilität und Tailstruktur wechseln sprunghaft. Prüft, ob ML-Methoden Strukturen finden, die GARCH nicht abbildet."
  } else {
    a <- PP$T2
    gg <- if (g == "lin") "g(X)=0{,}5\\,X_1+0{,}25\\,X_2" else "g(X)=1{,}4\\cdot\\mathbb 1\\{X_1>1\\}+0{,}4\\max(X_2,0)"
    rc <- c(a = "\\rho_c=0", b = "\\rho_c=0{,}5", c = "\\rho_c:\\ 0{,}2\\to0{,}8")[[key]]
    eqs <- c("L_t=\\mu+\\phi L_{t-1}+\\sigma_t z_t", "\\sigma_t^2=h_t\\,e^{g(X_{t-1})}/c,\\quad c=E[e^{g}]",
             "h_t=\\omega_h+(\\alpha_h z_{t-1}^2+\\beta_h)h_{t-1}", sprintf("z_t\\sim t_{%s}", fm(a$nu, 0)), gg,
             "X_{j,t}=\\rho_jX_{j,t-1}+\\sqrt{1-\\rho_j^2}\\,\\eta_{j,t}", sprintf("\\eta_t\\sim N(0,R(\\rho_c)),\\quad %s", rc))
    qq <- sprintf("X1, X2 relevant; X3–X6 korreliert, ohne Einfluss; X7–X16 Rauschen. Oracle: $q_\\tau=\\mu_t+\\sigma_t q^z_\\tau$, ξ = 1/ν = %s konstant. Fall c: Bruch am Trainingsende.", f2(1 / a$nu, 2))
    tt <- c(a = "Sauberster Fall: unkorrelierte Kovariaten. Findet die Methode X1/X2 und deren Form (linear vs. Schwelle)?",
            b = "Multikollinearität: X3–X6 sind korrelierte Köder. Wie stabil ist die Variablenauswahl, wie stark leidet die Genauigkeit?",
            c = "Strukturbruch der Kovariaten-Korrelation am Trainingsende, g bleibt gleich. Prüft die Robustheit gegen veränderte Kovariatenstruktur.")[[key]]
  }
  div(class = "sim-eq", lapply(eqs, D), p(HTML(qq)), div(class = "sim-test", HTML(paste0("<b>Was wird getestet:</b> ", tt))))
}

# ---- UI ---------------------------------------------------------------------------
ctl_bar <- function(tab, extra = NULL) {
  div(class = "sim-ctl",
      layout_columns(col_widths = c(2, 5, 2, 3), fill = FALSE,
                     selectInput(paste0(tab, "_tau"), "Quantilniveau τ", setNames(SIM$cfg$taus, paste0(100 * SIM$cfg$taus, " %")), selected = SIM$cfg$taus[2]),
                     checkboxGroupInput(paste0(tab, "_m"), "Methoden", METH[[tab]], selected = intersect(DEF[[tab]], METH[[tab]]), inline = TRUE),
                     radioButtons(paste0(tab, "_ref"), "Referenz", c("Unbedingte GPD" = "GPD", "GARCH-EVT" = "GARCH-EVT"), selected = "GPD"),
                     div(extra, selectInput(paste0(tab, "_imp"), "Methode für Interpretierbarkeit", IMP_M[[tab]], selected = IMP_M[[tab]][1]))))
}

tab_body <- function(tab) {
  t2 <- tab == "t2"
  tagList(
    ctl_bar(tab, if (t2) radioButtons("t2_g", "Einfluss-Funktion g", c("linear" = "lin", "Schwelle" = "thr"), selected = "lin", inline = TRUE)),
    p(class = "sim-read", "Ratio = Wurzel-MSE des log-Quantils relativ zur gewählten Referenz (< 1 = besser). „vorn“ = 95-%-Bootstrap-Intervall komplett unter 1, „hinten“ = komplett über 1."),
    sec("1", "#6c757d", "Datenerzeugender Prozess und Testziel", cols3(tab, function(k) uiOutput(oid("eq", tab, k)))),
    if (t2) sec("2", "#8E44AD", "Kovariaten: Korrelationsstruktur",
                cols3(tab, function(k) tagList(plotOutput(oid("corr", tab, k), height = "230px"), plotOutput(oid("roll", tab, k), height = "170px"))),
                p(class = "sim-read", "Oben: empirische Korrelation von X1–X8 im Training bzw. im Testfenster (eine Wiederholung). Unten: gleitende Korrelation X1–X2 (Fenster 100, DCC-ähnlich); gestrichelt: Trainingsende."),
                deut(paste0("d_", tab, "_corr"))),
    sec(if (t2) "3" else "2", "#2980B9", "Zeitverlauf: VaR mit Exceedances, GPD-Skala σ, Formparameter ξ",
        cols3(tab, function(k) plotOutput(oid("line", tab, k), height = "560px")),
        p(class = "sim-read", "Hellblau: Verlust L; rote Punkte: Verluste über dem wahren (Oracle-)VaR; gestrichelt: unbedingte GPD. σ, ξ gelten für die GPD über dem bedingten 90-%-Quantil. ",
          "Bei Regime-DGP C sind Oracle-σ und -ξ nur näherungsweise definiert (inverse Hazard-Rate der Mischverteilung)."),
        deut(paste0("d_", tab, "_line"))),
    sec(if (t2) "4" else "3", "#16A085", "Genauigkeit gegenüber der Referenz",
        cols3(tab, function(k) tagList(plotOutput(oid("acc", tab, k), height = "300px"), tableOutput(oid("acct", tab, k)))),
        deut(paste0("d_", tab, "_acc"))),
    sec(if (t2) "5" else "4", "#C0392B", "Kalibrierung",
        cols3(tab, function(k) plotOutput(oid("cal", tab, k), height = "300px")),
        p(class = "sim-read", "Punkt = mittlere Verletzungsrate; gestrichelt = nominal. Gefüllt: höchstens 10 % der Wiederholungen lehnen den Christoffersen-CC-Test ab; leer: mehr."),
        deut(paste0("d_", tab, "_cal"))),
    sec(if (t2) "6" else "5", "#D35400", "Interpretierbarkeit: was hat die Methode gelernt?",
        h6("Permutations-Importance (Anstieg des log-Quantil-RMSE zum Oracle)"),
        cols3(tab, function(k) plotOutput(oid("imp", tab, k), height = "300px")),
        if (t2) tagList(h6("Effekt-Rekonstruktion: Einfluss von X1 auf das log-Quantil (zentriert) vs. Wahrheit"),
                        cols3(tab, function(k) plotOutput(oid("eff", tab, k), height = "260px"))),
        h6("Spezialchecks"),
        cols3(tab, function(k) tagList(
          p(class = "sim-read", "GARCH-EVT: geschätzte Parameter (Mittel ± Sd) vs. Wahrheit"), tableOutput(oid("gpar", tab, k)),
          if (t2) tagList(p(class = "sim-read", "GARCH-EVT-L1: Koeffizienten (Mittel ± Sd) vs. wahres g"), plotOutput(oid("l1", tab, k), height = "230px")),
          p(class = "sim-read", "EGAM: ξ̂ und log σ̂ über dem Glättungsmerkmal I3 (Volatilität)"), plotOutput(oid("egam", tab, k), height = "260px"),
          p(class = "sim-read", textOutput(oid("treehead", tab, k), inline = TRUE)),
          verbatimTextOutput(oid("tree", tab, k)), tableOutput(oid("phase", tab, k)))),
        deut(paste0("d_", tab, "_int")))
  )
}

sim_ui <- function() {
  if (is.null(SIM))
    return(div(class = "p-4", h3("Simulation"),
               p(class = "text-muted", "Noch keine Ergebnisse. Lokal ausführen: source(\"scripts/03_simulation.R\"), danach die App neu exportieren.")))
  tagList(
    tags$style(HTML(SIM_CSS)),
    navset_pill(
      nav_panel("Setup & Validierung",
                sec("0", "#6c757d", "Versuchsaufbau", tableOutput("sim_design"), p(class = "sim-read", textOutput("sim_meta", inline = TRUE))),
                sec("1", "#2980B9", "Kovariaten: intern (F_int) und extern (F_ext)",
                    tableOutput("sim_cov"),
                    p(class = "sim-read", "F_int gibt es in T1 und T2. F_ext gibt es nur in T2 (16 simulierte Variablen, nicht aus den Verlusten berechnet). ",
                      "Der T2-Vergleich zeigt, ob F_ext über die eigene Verlusthistorie hinaus etwas bringt.")),
                sec("2", "#8E44AD", "DGP-Validierung: treffen die simulierten Daten den S&P 500?", tableOutput("sim_valid"), deut("sim_d_valid")),
                tags$details(class = "sim-fold", tags$summary("Sensitivität: n_train = 5000 statt 2000 (DGP A)"),
                             p(class = "sim-read", "Zeigt, ob eine Lücke zu GARCH-EVT an der Stichprobengröße liegt. Referenz, τ und Methoden wie im Tab T1."),
                             plotOutput("sim_p_5000", height = "300px"), uiOutput("sim_d_5000"))),
      nav_panel("T1 · intern", tab_body("t1")),
      nav_panel("T2 · extern", tab_body("t2"))
    )
  )
}

# ---- Server -----------------------------------------------------------------------
sim_server <- function(input, output, session) {
  if (is.null(SIM)) return(invisible())
  ul <- function(x) tags$ul(lapply(x[nzchar(x)], function(s) tags$li(HTML(s))))
  shiny_need <- function(ok, msg) shiny::validate(shiny::need(ok, msg))

  # ---- Setup
  output$sim_design <- renderTable(data.frame(
    Methode = c("Unbedingte GPD", "GARCH-EVT", "GARCH-EVT-L1", "EXQAR", "EGAM (F_int)", "EGAM (F_int+F_ext)", "ERF (F_int)", "ERF (F_int+F_ext)", "EQRN"),
    Informationsmenge = c("keine", "F_int (eigene Verluste via AR-GARCH)", "F_int + F_ext (nur T2; Lasso auf Vola-Skala)", "F_int, linear",
                          "Schwelle: F_int linear; GAM nur I1, I2, I3", "wie EGAM (F_int), plus alle X linear in σ (T2)", "F_int", "F_int + F_ext (T2)", "wie ERF (falls berechnet), ξ variabel"),
    check.names = FALSE), striped = TRUE)
  output$sim_cov <- renderTable(data.frame(
    Gruppe = c("Intern (F_int)", "", "", "", "Extern (F_ext), nur T2", "", ""),
    Variablen = c("I1", "I2", "I3", "I4–I7, I8", "X1, X2", "X3–X6", "X7–X16"),
    Inhalt = c("L(t−1)", "|L(t−1)|", "rollierende Volatilität (22 Tage), verzögert", "L(t−2) bis L(t−5); EWMA-Volatilität (λ = 0,94)",
               "relevant: gehen über g(X(t−1)) in σ(t)² ein (linear oder Schwelle)",
               "AR(1), mit X1/X2 korreliert, aber ohne Einfluss (Köder)", "reines Rauschen, iid"),
    `Gesehen von` = c("alle Methoden außer GPD (die sieht keine Kovariaten)", "", "EGAM: Glättungsterm s(I3)", "",
                      "GARCH-EVT-L1, ERF (F_int+F_ext), EGAM (F_int+F_ext)", "dto. (Multikollinearitäts-Test in Fall b/c)", "dto. (Lasso/ERF sollen sie ignorieren)"),
    check.names = FALSE), striped = TRUE)
  output$sim_meta <- renderText(sprintf("%d Wiederholungen je Zelle · n_test = %d · τ₀: ERF/EXQAR/EGAM 0,8, GARCH-EVT 0,9 · erzeugt am %s · GBEX noch nicht enthalten.",
                                        SIM$cfg$n_rep, SIM$cfg$n_te, format(SIM$cfg$created)))
  output$sim_valid <- renderTable({
    v <- SIM$valid; data.frame(DGP = v$dgp, Statistik = v$statistic, Simulation = f2(v$sim, 3), `Ziel (S&P 500)` = f2(v$target, 3), check.names = FALSE)
  }, striped = TRUE)
  output$sim_d_valid <- renderUI({
    v <- SIM$valid; v$dev <- ifelse(grepl("Verletzung", v$statistic), abs(v$sim - v$target) / v$target, abs(v$sim - v$target) / abs(v$target))
    bad <- v[is.finite(v$dev) & v$dev > 0.3 & !grepl("kurtosis|Schiefe", v$statistic), ]
    ul(c(if (nrow(bad)) sprintf("<b>DGP %s</b>: %s weicht um %.0f %% vom Ziel ab (%s statt %s). → Parameter nachziehen, bevor die Ergebnisse gedeutet werden.",
                                bad$dgp, bad$statistic, 100 * bad$dev, f2(bad$sim, 3), f2(bad$target, 3))
         else "Alle maßgeblichen Kennzahlen liegen innerhalb von 30 % um das Ziel.",
         "Schiefe und Exzesskurtosis sind nur Info: bei Tail-Index 1/ξ &lt; 4 ist das 4. Moment unendlich, die Stichprobenwerte springen stark. Maßgeblich: ξ, θ, Std.abw.",
         "Oracle-Verletzungsraten müssen dem nominalen Niveau entsprechen; sonst ist der wahre VaR falsch implementiert, nicht die Methoden."))
  })
  output$sim_p_5000 <- renderPlot({
    d <- S_ALL[S_ALL$cell %in% c("T1-A", "T1-A-5000") & S_ALL$ref == "GARCH-EVT" & abs(S_ALL$tau - SIM$cfg$taus[2]) < 1e-9 &
                 S_ALL$method != "GARCH-EVT" & is.finite(S_ALL$ratio), ]
    shiny_need(nrow(d) > 0, "Ratios brauchen mindestens 5 Wiederholungen.")
    d$lab <- cell_lab(d$cell)
    ggplot(d, aes(ratio, method, colour = lab)) + geom_vline(xintercept = 1, linetype = 2, colour = "grey40") +
      geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(0.5), size = 0.4) + scale_x_log10() +
      labs(x = "Ratio zu GARCH-EVT (τ = 99 %; < 1 = besser)", y = NULL, colour = NULL) + THEME
  })
  output$sim_d_5000 <- renderUI({
    d <- S_ALL[S_ALL$cell %in% c("T1-A", "T1-A-5000") & S_ALL$ref == "GARCH-EVT" & abs(S_ALL$tau - SIM$cfg$taus[2]) < 1e-9 & is.finite(S_ALL$ratio) &
                 S_ALL$method %in% c("ERF (F_int)", "EGAM (F_int)"), ]
    if (!nrow(d)) return(NULL)
    m <- d$method[1]; r2 <- d$ratio[d$method == m & d$cell == "T1-A"]; r5 <- d$ratio[d$method == m & d$cell == "T1-A-5000"]
    if (!length(r2) || !length(r5)) return(NULL)
    ul(sprintf("<b>%s:</b> Ratio %s → %s. %s", m, f2(r2), f2(r5),
               if (r5 < r2 * 0.9) "Die Lücke schrumpft mit mehr Daten: das Problem ist die Stichprobengröße, nicht die Methode." else "Die Lücke bleibt: sie liegt nicht an der Stichprobengröße."))
  })

  # ---- T1 / T2
  lapply(c("t1", "t2"), function(tab) {
    force(tab); keys <- KEYS[[tab]]
    g    <- reactive(if (tab == "t2") input$t2_g else "lin")
    tau  <- reactive(as.numeric(input[[paste0(tab, "_tau")]]))
    meth <- reactive(input[[paste0(tab, "_m")]])
    ref  <- reactive(input[[paste0(tab, "_ref")]])
    impm <- reactive(input[[paste0(tab, "_imp")]])
    cell <- function(k) cell_of(tab, k, g())
    Sx   <- function(k) { d <- S_ALL[S_ALL$cell == cell(k) & abs(S_ALL$tau - tau()) < 1e-9 & S_ALL$ref == ref(), ]; d[d$method %in% c(ref(), meth()), ] }
    need_ratio <- function(d) shiny_need(any(is.finite(d$ratio[d$method != ref()])), "Ratios und Intervalle brauchen mindestens 5 Wiederholungen (N_REP).")
    nom <- reactive(1 - tau())
    THEME_S <- function() THEME + theme(legend.position = "none")

    for (k in keys) local({
      k <- k; id <- function(kind) oid(kind, tab, k)

      output[[id("eq")]] <- renderUI(eq_html(tab, k, g()))

      if (tab == "t2") {
        output[[id("corr")]] <- renderPlot({
          cr <- SIM$corr[[cell(k)]]; shiny_need(!is.null(cr), "Keine Korrelationsdaten.")
          mk <- function(M, lab) { d <- expand.grid(i = colnames(M), j = rownames(M)); d$r <- as.vector(M); d$per <- lab; d }
          d <- rbind(mk(cr$tr, "Training"), mk(cr$te, "Test")); d$per <- factor(d$per, c("Training", "Test"))
          d$i <- factor(d$i, colnames(cr$tr)); d$j <- factor(d$j, rev(rownames(cr$tr)))
          ggplot(d, aes(i, j, fill = r)) + geom_tile() + geom_text(aes(label = sprintf("%.1f", r)), size = 2) +
            scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", limits = c(-1, 1), guide = "none") +
            facet_wrap(~per) + labs(x = NULL, y = NULL) + THEME + theme(axis.text = element_text(size = 6))
        })
        output[[id("roll")]] <- renderPlot({
          r <- SIM$roll[SIM$roll$cell == cell(k), ]; shiny_need(nrow(r) > 0, "Keine Daten.")
          ggplot(r, aes(t, r)) + geom_line(colour = "#8E44AD") + geom_vline(xintercept = SIM$cfg$n_tr, linetype = 2) +
            coord_cartesian(ylim = c(-0.3, 1)) + labs(x = "Tag (0 = Trainingsbeginn)", y = "Korr(X1, X2), 100 Tage") + THEME
        })
      }

      output[[id("line")]] <- renderPlot({
        ln <- SIM$line[[cell(k)]]; f <- ln$f; L <- ln$L; f <- f[f$series %in% c("Oracle", meth()), ]
        P1 <- sprintf("VaR (τ = %s) und Verlust", f2(SIM$cfg$taus[2], 2)); P2 <- "GPD-Skala σ"; P3 <- "GPD-Form ξ"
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
          geom_point(data = transform(exc, panel = factor(P1, levels = levels(dl$panel))), aes(t, L), colour = "#E41A1C", size = 1.2) +
          scale_colour_manual(values = PAL_M, name = NULL) + facet_grid(panel ~ ., scales = "free_y") +
          labs(x = "Testtag", y = NULL) + THEME + theme(legend.position = "bottom")
      })

      output[[id("acc")]] <- renderPlot({
        d <- Sx(k); need_ratio(d); d <- d[d$method != ref() & is.finite(d$ratio), ]
        ggplot(d, aes(ratio, method, colour = verd)) + geom_vline(xintercept = 1, linetype = 2, colour = "grey40") +
          geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.4) + scale_x_log10() +
          scale_colour_manual(values = PAL_V, name = NULL, drop = FALSE) +
          labs(x = paste0("Ratio zu ", ref(), " (< 1 besser)"), y = NULL) + THEME + theme(legend.position = "bottom")
      })
      output[[id("acct")]] <- renderTable({
        d <- Sx(k); d <- d[order(d$rmse_abs), ]
        data.frame(Methode = d$method, `√MSE` = f2(d$rmse_abs, 3),
                   Ratio = ifelse(is.finite(d$ratio) & d$method != ref(), f2(d$ratio, 2), "–"),
                   Urteil = ifelse(is.na(d$verd) | d$method == ref(), "Referenz", c(vorn = "▲ vorn", gleichauf = "= gleichauf", hinten = "▼ hinten")[d$verd]),
                   check.names = FALSE)
      }, striped = TRUE)

      output[[id("cal")]] <- renderPlot({
        d <- Sx(k); d$pass <- ifelse(d$cc_rej <= 0.10, "bestanden", "abgelehnt")
        ggplot(d, aes(100 * viol, method, colour = method, shape = pass)) +
          geom_vline(xintercept = 100 * nom(), linetype = 2, colour = "grey30") + geom_point(size = 3) +
          scale_colour_manual(values = PAL_M, guide = "none") + scale_shape_manual(values = c(bestanden = 16, abgelehnt = 1), name = NULL) +
          labs(x = "Verletzungsrate (%)", y = NULL) + THEME + theme(legend.position = "bottom")
      })

      output[[id("imp")]] <- renderPlot({
        d <- SIM$imp[SIM$imp$cell == cell(k) & SIM$imp$method == impm(), ]; shiny_need(nrow(d) > 0, "Für diese Methode nicht verfügbar.")
        d$var <- factor(d$var, levels = rev(unique(c(paste0("I", 1:8), paste0("X", 1:16))))); d$typ <- type_var(as.character(d$var))
        ggplot(d, aes(mean, var, fill = typ)) + geom_col() + geom_linerange(aes(xmin = mean - sd, xmax = mean + sd), colour = "grey30") +
          scale_fill_manual(values = PAL_T, name = NULL) + labs(x = "Δ RMSE(log-Quantil)", y = NULL) + THEME +
          theme(legend.position = "bottom", axis.text.y = element_text(size = 7))
      })

      if (tab == "t2") {
        output[[id("eff")]] <- renderPlot({
          d <- SIM$pd[SIM$pd$cell == cell(k) & SIM$pd$method %in% meth(), ]; shiny_need(nrow(d) > 0, "Keine Effekt-Daten für die gewählten Methoden.")
          tr <- d[!duplicated(d$x), c("x", "truth")]
          ggplot(d, aes(x, est, colour = method)) + geom_line(linewidth = 0.7) +
            geom_line(data = tr, aes(x, truth), inherit.aes = FALSE, colour = "black", linetype = "dashed", linewidth = 0.9) +
            scale_colour_manual(values = PAL_M, name = NULL) +
            labs(x = "X1 (t−1)", y = "Effekt auf log-Quantil", caption = "schwarz gestrichelt: Wahrheit (g/2)") + THEME + theme(legend.position = "bottom")
        })
        output[[id("l1")]] <- renderPlot({
          d <- SIM$l1[SIM$l1$cell == cell(k), ]; shiny_need(nrow(d) > 0, "GARCH-EVT-L1 nicht gelaufen.")
          d$var <- factor(d$var, levels = paste0("X", 1:16)); d$typ <- type_var(as.character(d$var))
          ggplot(d, aes(var, mean, colour = typ)) + geom_hline(yintercept = 0, colour = "grey60") +
            geom_pointrange(aes(ymin = mean - sd, ymax = mean + sd), size = 0.3) +
            geom_point(aes(y = truth), shape = 18, size = 2.6, colour = "black", na.rm = TRUE) +
            scale_colour_manual(values = PAL_T, name = NULL) + labs(x = NULL, y = "Koeffizient (log-Link)", caption = "◆ wahrer Wert (nur bei linearem g)") +
            THEME + theme(legend.position = "none", axis.text.x = element_text(size = 6, angle = 90))
        })
      }

      output[[id("gpar")]] <- renderTable({
        d <- SIM$gpar[SIM$gpar$cell == cell(k), ]; shiny_need(nrow(d) > 0, "Keine Parameter.")
        lab <- c(mu = "μ", ar1 = "φ", omega = "ω", alpha1 = "α", beta1 = "β", persist = "α+β")
        data.frame(Parameter = lab[as.character(d$par)], `Schätzung (Mittel ± Sd)` = sprintf("%s ± %s", f2(d$mean, 3), f2(d$sd, 3)),
                   Wahrheit = ifelse(is.na(d$truth), "–", f2(d$truth, 3)), check.names = FALSE)
      }, striped = TRUE)

      output[[id("egam")]] <- renderPlot({
        d <- SIM$egam[SIM$egam$cell == cell(k), ]; shiny_need(nrow(d) > 0, "EGAM nicht gelaufen.")
        d <- rbind(data.frame(panel = "ξ̂ (schwarz: Oracle)", I3 = d$I3, y = d$xi, o = d$xi_or),
                   data.frame(panel = "log σ̂", I3 = d$I3, y = d$lsc, o = NA_real_))
        ggplot(d, aes(I3, y)) + geom_point(colour = "#B8860B", size = 0.5, alpha = 0.5) +
          geom_point(aes(y = o), colour = "black", size = 0.4, na.rm = TRUE) +
          facet_grid(panel ~ ., scales = "free_y") + labs(x = "I3 (rollierende Volatilität)", y = NULL) + THEME
      })

      tr_ <- reactive(SIM$tree[[cell(k)]])
      output[[id("treehead")]] <- renderText({
        t <- tr_(); if (is.null(t)) "ERF-Surrogatbaum nicht verfügbar." else
          sprintf("ERF-Surrogatbaum (%s, Tiefe 3): erklärt R² = %s des ERF-Quantilverlaufs. Lesart: Bedingung, Tage im Knoten, Ø VaR; * = Endknoten.", t$method, f2(t$r2, 2))
      })
      output[[id("tree")]] <- renderText({ t <- tr_(); if (is.null(t)) "" else paste(t$txt, collapse = "\n") })
      output[[id("phase")]] <- renderTable({
        t <- tr_(); shiny_need(!is.null(t), "")
        ph <- t$phase; w <- tapply(ph$share, list(ph$block, ph$node), sum); w <- w[, colSums(w) > 0, drop = FALSE]
        out <- data.frame(Phase = paste0("Testviertel ", rownames(w)), `Ø VaR` = f2(as.numeric(t$qblock[rownames(w)]), 2), check.names = FALSE)
        for (j in colnames(w)) out[[paste0("Knoten ", j)]] <- sprintf("%.0f %%", 100 * w[, j])
        out
      }, striped = TRUE)
    })

    # ---- Deutungen je Abschnitt (über alle drei Varianten)
    if (tab == "t2") output$d_t2_corr <- renderUI(ul(c(
      "Fall a: Off-Diagonale ≈ 0: X3–X6 sind unabhängige Variablen ohne Einfluss, die Auswahl ist leicht.",
      "Fall b: Block X1–X6 um 0,5 korreliert: X3–X6 imitieren die relevanten X1, X2 (Multikollinearität).",
      "Fall c: gleitende Korrelation springt am Trainingsende von ≈ 0,2 auf ≈ 0,8: die im Training gelernte Kovariatenstruktur gilt im Test nicht mehr."
    )))

    output[[paste0("d_", tab, "_line")]] <- renderUI({
      l <- vapply(keys, function(k) {
        ln <- SIM$line[[cell(k)]]; orc <- ln$f[ln$f$series == "Oracle", ]; n <- sum(ln$L$L > orc$q[match(ln$L$t, orc$t)])
        sprintf("<b>%s:</b> %d Verluste über dem wahren VaR (erwartet ≈ %.0f).", KEY_LAB[[tab]][[k]], n, (1 - SIM$cfg$taus[2]) * nrow(ln$L))
      }, "")
      ul(c(l, "Clustern die Exceedances, passt das zu θ &lt; 1 (Extremalindex).",
           "<b>σ-Panel:</b> Folgt eine Methode der schwarzen Linie, bildet sie die zeitvariable Tailskala ab; waagerecht (GPD) heißt: erkennt Krisenphasen nicht.",
           "<b>ξ-Panel:</b> Bei A, B und T2 ist das wahre ξ konstant (flache Oracle-Linie), Schwanken der Methoden ist Schätzrauschen. Nur bei C variiert ξ wirklich (näherungsweise Oracle).",
           "Springt eine Methode nach Exceedance-Clustern erst verzögert hoch, reagiert sie zu langsam (Rolling-Merkmale statt Filter)."))
    })

    output[[paste0("d_", tab, "_acc")]] <- renderUI({
      l <- vapply(keys, function(k) {
        d <- Sx(k); d <- d[d$method != ref() & !is.na(d$verd), ]
        if (!nrow(d)) return(sprintf("<b>%s:</b> keine Intervalle (zu wenige Wiederholungen).", KEY_LAB[[tab]][[k]]))
        s <- function(v) { m <- d$method[d$verd == v]; if (length(m)) paste(m, collapse = ", ") else "–" }
        sprintf("<b>%s:</b> vorn: %s · gleichauf: %s · hinten: %s", KEY_LAB[[tab]][[k]], s("vorn"), s("gleichauf"), s("hinten"))
      }, "")
      extra <- if (tab == "t1") c(
        "<b>A:</b> GARCH-EVT vorn ist hier erwartet (Heimvorteil) und sagt nichts über Überlegenheit; schlägt eine andere Methode GARCH-EVT auf dessen Heimat-DGP, ist das ein starkes Ergebnis.",
        "<b>B:</b> Schrumpft der Abstand gegenüber A, liegt das an der Fehlspezifikation (kein Leverage-Term).",
        "<b>C:</b> Ist eine ML-Methode außerhalb der GARCH-Familie vorn, erfasst sie Struktur, die GARCH nicht abbildet.")
      else c(
        "Mit F_ext vorn gegenüber F_int-Methoden heißt: die externen Kovariaten tragen Information; erst dann lohnt der Vergleich lineare (L1) vs. flexible Methoden (ERF, EGAM).",
        "<b>g linear / Schwelle:</b> L1 sollte bei linearem g, ERF bei der Schwelle vorn liegen (Heimvorteil); alles andere ist ein Befund.",
        "<b>Fall b/c:</b> Verschlechtert sich eine Methode von a nach b, leidet sie unter Multikollinearität; von a nach c unter dem Strukturbruch.")
      ul(c(if (ref() == "GPD") "Referenz GPD: „vorn“ heißt, die bedingte Information bringt gegenüber der unbedingten Tailschätzung etwas." else
        "Referenz GARCH-EVT: „vorn“ heißt, die Methode schlägt die parametrische Standardlösung.", l, extra))
    })

    output[[paste0("d_", tab, "_cal")]] <- renderUI({
      l <- vapply(keys, function(k) {
        d <- Sx(k); d$dev <- d$viol / nom(); b <- d[d$cc_rej > 0.2 | d$dev > 1.5 | d$dev < 0.5, ]
        if (!nrow(b)) sprintf("<b>%s:</b> keine auffällige Kalibrierung.", KEY_LAB[[tab]][[k]])
        else sprintf("<b>%s:</b> auffällig: %s.", KEY_LAB[[tab]][[k]], paste0(b$method, " (", f2(100 * b$viol, 2), " %)", collapse = ", "))
      }, "")
      ul(c("Kleiner RMSE bei falscher Verletzungsrate heißt: das Quantil ist verzerrt, nicht nur verrauscht. Auffällig = Rate &gt; 1,5× bzw. &lt; 0,5× nominal oder CC-Ablehnung &gt; 20 %.", l,
           if (tau() >= 0.995) "Bei τ = 99,5 % und 1000 Testtagen gibt es nur ≈ 5 erwartete Verletzungen; die Tests haben wenig Power."))
    })

    output[[paste0("d_", tab, "_int")]] <- renderUI({
      m <- impm(); l <- character()
      for (k in keys) {
        d <- SIM$imp[SIM$imp$cell == cell(k) & SIM$imp$method == m, ]
        if (nrow(d)) {
          d <- d[order(-d$mean), ]; top <- paste0(d$var[1:min(3, nrow(d))], collapse = ", ")
          if (tab == "t2") { tot <- sum(pmax(d$mean, 0)); rel <- sum(pmax(d$mean[d$var %in% c("X1", "X2")], 0)); noi <- sum(pmax(d$mean[d$var %in% paste0("X", 7:16)], 0))
          l <- c(l, sprintf("<b>%s (%s):</b> wichtigste Merkmale %s; Importance-Anteil X1+X2 %.0f %%, Rauschen X7–X16 %.0f %%.", KEY_LAB[[tab]][[k]], m, top, 100 * rel / max(tot, 1e-12), 100 * noi / max(tot, 1e-12)))
          } else l <- c(l, sprintf("<b>%s (%s):</b> wichtigste Merkmale %s. Volatilitätsmaße (I3, I8) zuerst heißt: die Methode lernt das Volatilitätsclustering.", KEY_LAB[[tab]][[k]], m, top))
        }
        tr <- SIM$tree[[cell(k)]]
        if (!is.null(tr)) l <- c(l, sprintf("Surrogatbaum %s: R² = %s. %s", KEY_LAB[[tab]][[k]], f2(tr$r2, 2),
                                            if (tr$r2 >= 0.8) "Der ERF-Verlauf ist durch wenige Regeln erklärbar." else "Der ERF-Verlauf ist komplexer als ein flacher Baum."))
      }
      if (tab == "t2") {
        d <- SIM$pd[SIM$pd$cell %in% vapply(keys, cell, "") & SIM$pd$method %in% meth(), ]
        if (nrow(d)) { e <- aggregate((est - truth)^2 ~ method, d, function(v) sqrt(mean(v))); names(e)[2] <- "r"
        l <- c(l, paste0("<b>Effekt X1:</b> RMSE zur Wahrheit – ", paste(sprintf("%s %s", e$method, f2(e$r, 3)), collapse = "; "),
                         ". Kleiner = rekonstruiert die wahre Form besser (bei Schwelle: Sprung bei X1 = 1)."))
        }
        sl <- if (is.null(SIM$sel)) NULL else SIM$sel[SIM$sel$cell %in% vapply(keys, cell, ""), ]
        if (!is.null(sl) && nrow(sl)) l <- c(l, sprintf("<b>L1-Auswahl:</b> relevante X1/X2 in %.0f %%, korrelierte X3–X6 in %.0f %%, Rauschen in %.0f %% der Wiederholungen gewählt.",
                                                        100 * mean(sl$freq[sl$var %in% c("X1", "X2")]), 100 * mean(sl$freq[sl$var %in% paste0("X", 3:6)]), 100 * mean(sl$freq[sl$var %in% paste0("X", 7:16)])))
      }
      l <- c(l, "<b>GARCH-EVT-Parameter:</b> Weichen α, β von der Wahrheit ab, ist das Modell fehlspezifiziert (B, C) bzw. fängt die Kovariaten-Skala nur indirekt ein (T2, „Wahrheit“ = h-Teil).",
             "<b>EGAM:</b> Zeigt ξ̂ über I3 einen Trend, obwohl das wahre ξ konstant ist (A, B, T2), lernt das GAM Scheineffekte.",
             "ERF-Importance/Effekt: nur das Schwellenquantil q₀ variiert, (ξ, σ) global – gezeigt wird die Rolle der Merkmale im Quantil.")
      ul(l)
    })
  })
}

# =============================================================================
#  Einbindung in app.R (3 Änderungen):
#   1) nach source("helpers.R"):            source("sim_tab.R", local = TRUE)
#   2) Platzhalter-Tab ersetzen durch:      nav_panel("Simulation", sim_ui()),
#   3) am Anfang von server():              sim_server(input, output, session)
# =============================================================================
