# =============================================================================
#  sim_tab.R – Seiten 2, 3 (Penalisierung), 4, 5, 7 (UI + Server), Version 3
#  Liest data/simulation.rds (erzeugt von scripts/03_simulation.R). Nur ggplot2 / Base-R -> Shinylive-tauglich.
#  Aufbau: siehe "# ---- UI" (Seiten nach den Schritten der Übersicht).
#  In T1/T2: Abschnitte als Zeilen, Varianten (DGP bzw. Korrelationsfall) nebeneinander.
#  Einbindung in app.R: siehe Kommentar ganz unten.
# =============================================================================

SIM <- tryCatch(readRDS("data/simulation.rds"), error = function(e) NULL)
PEN <- tryCatch(readRDS("data/penalty.rds"), error = function(e) NULL)
THR <- tryCatch(readRDS("data/threshold.rds"), error = function(e) NULL)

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


# ---- Penalisierung: sqrt(MISE) in Abhängigkeit von der Strafe -----------------------
pen_body <- function() {
  if (is.null(PEN)) return(div(class = "p-3", p(class = "text-muted",
                                                "Noch keine Ergebnisse. Lokal ausführen: PEN_REP=30 Rscript scripts/04_penalty.R, danach App neu starten/exportieren.")))
  tagList(
    div(class = "sim-ctl", layout_columns(col_widths = c(3, 9), fill = FALSE,
                                          selectInput("pen_tau", "Quantilniveau τ", setNames(PEN$cfg$taus, paste0(100 * PEN$cfg$taus, " %")), selected = PEN$cfg$taus[2]),
                                          p(class = "sim-read", sprintf("%d Wiederholungen je Zelle · Fehlermaß √(mittlerer quadrierter Fehler des log-Quantils gegen den Oracle-VaR) ≈ √MISE · Band: 95 %%-Intervall über die Wiederholungen · gestrichelte Linien: Methoden ohne Strafe sowie die anderen Methoden in Standardeinstellung (ERF λ = 1, L1 lambda.min, EGAM „ts“).", PEN$cfg$n_rep)))),
    sec("3.2", "#009E73", "ERF-Formstrafe λ – Hilft die Strafe auf ξ?",
        plotOutput("pen_erf", height = "340px"),
        p(class = "sim-read", "λ = 0: ungestraft (lokales ξ je Bin). Großes λ: ξ praktisch konstant (globaler Fit). Skala: Mittel der negativen Log-Likelihood je Exceedance."),
        deut("pen_d_erf")),
    sec("3.3", "#56B4E9", "L1-Pfad – Wie viel Regularisierung brauchen die Kovariaten?",
        plotOutput("pen_l1", height = "340px"),
        p(class = "sim-read", "Links: starke Strafe (alle Koeffizienten 0, entspricht GARCH-EVT mit Normierung), rechts: schwache Strafe. Dreieck = lambda.min, Raute = lambda.1se (Mittel der Kreuzvalidierung)."),
        deut("pen_d_l1")),
    sec("3.4", "#B8860B", "EGAM-ξ-Modell – Trägt ein variables ξ etwas bei?",
        plotOutput("pen_egam", height = "340px"),
        p(class = "sim-read", "Konstant = ξ ohne Kovariate (stärkste Strafe), \"ts\" = Smooth, den REML auf konstant zurückschrumpfen darf, \"tp\" = Smooth mit unbestraftem linearem Anteil."),
        deut("pen_d_egam"))
  )
}


# ---- Schwelle tau0 (Schritt 3.5) ---------------------------------------------------------
PAL_B <- c("GPD" = "#999999", "GARCH-EVT" = "#0072B2", "GARCH-EVT-L1" = "#56B4E9", "EXQAR" = "#E69F00", "EGAM" = "#6A3D9A", "ERF" = "#D55E00")
thr_body <- function() {
  if (is.null(THR)) return(div(class = "p-3", p(class = "text-muted",
                                                "Noch keine Ergebnisse. Lokal ausführen: THR_REP=30 Rscript scripts/05_threshold.R, danach App neu starten/exportieren.")))
  tagList(
    div(class = "sim-ctl", layout_columns(col_widths = c(3, 9), fill = FALSE,
                                          selectInput("thr_tau", "Quantilniveau τ", setNames(THR$cfg$taus, paste0(100 * THR$cfg$taus, " %")), selected = THR$cfg$taus[2]),
                                          p(class = "sim-read", sprintf("%d Wiederholungen je Zelle · x: Schwellenniveau τ₀ (bei GPD/GARCH-EVT: Quantil der Verluste bzw. Residuen, bei EXQAR/ERF/EGAM: Quantil der Regression) · Fehlermaß √(mittlerer quadrierter log-Quantil-Fehler zum Oracle) · Band: 95 %%-Intervall. Hauptlauf: τ₀ = 0,8 für alle Methoden.", THR$cfg$n_rep)))),
    sec("3.5", "#7F8C8D", "Schwelle τ₀ – Wie robust ist das Ergebnis gegen die Schwellenwahl?",
        plotOutput("thr_plot", height = "360px"),
        p(class = "sim-read", "Niedrige Schwelle: mehr Exceedances, aber Bias (GPD gilt nur asymptotisch). Hohe Schwelle: weniger Bias, aber größere Varianz. Der günstigste Wert je Methode zeigt, ob 0,8 als gemeinsame Schwelle fair ist."),
        deut("thr_d")))
}

# ---- UI ---------------------------------------------------------------------------
# Seitenstruktur (Schritte der Übersicht):
#   2 · Simulation bauen        -> sim_ui_build()     Versuchsaufbau & Validierung | T1 · DGP | T2 · DGP
#   3 · Methoden einstellen     -> pen_body()         (Rest in app.R: Methoden, Schwelle)
#   4 · Methoden vergleichen    -> sim_ui_compare()   T1 | T2: Genauigkeit, Zeitverlauf, Kalibrierung
#   5 · Verstehen, warum        -> sim_ui_explain()   T1 | T2: Wichtigkeit, Effekt, gelernte Struktur
#   7 · Robustheit prüfen       -> sim_ui_robust()
need_sim <- function(title) div(class = "p-4", h3(title),
                                p(class = "text-muted", "Noch keine Ergebnisse. Lokal ausführen: source(\"scripts/03_simulation.R\"), danach die App neu exportieren."))

ctl_bar <- function(tab, extra = NULL) {          # Steuerleiste der Vergleichsseite (Schritt 4)
  div(class = "sim-ctl",
      layout_columns(col_widths = c(2, 5, 2, 3), fill = FALSE,
                     selectInput(paste0(tab, "_tau"), "Quantilniveau τ", setNames(SIM$cfg$taus, paste0(100 * SIM$cfg$taus, " %")), selected = SIM$cfg$taus[2]),
                     checkboxGroupInput(paste0(tab, "_m"), "Methoden", METH[[tab]], selected = intersect(DEF[[tab]], METH[[tab]]), inline = TRUE),
                     radioButtons(paste0(tab, "_ref"), "Referenz", c("Unbedingte GPD" = "GPD", "GARCH-EVT" = "GARCH-EVT"), selected = "GPD"),
                     div(extra)))
}

build_body <- function(tab) {                      # Schritt 2: DGP und Kovariaten je Variante
  t2 <- tab == "t2"
  tagList(
    sec("2.3", "#6c757d", "Datenerzeugender Prozess – Was wird in dieser Variante getestet?", cols3(tab, function(k) uiOutput(oid("eq", tab, k)))),
    if (t2) sec("2.4", "#8E44AD", "Kovariaten-Korrelation – Wie stark hängen relevante, Köder- und Rauschvariablen zusammen?",
                cols3(tab, function(k) tagList(plotOutput(oid("corr", tab, k), height = "230px"), plotOutput(oid("roll", tab, k), height = "170px"))),
                p(class = "sim-read", "Oben: empirische Korrelation von X1–X8 im Training bzw. im Testfenster (eine Wiederholung). Unten: gleitende Korrelation X1–X2 (Fenster 100); gestrichelt: Trainingsende."),
                deut(paste0("d_", tab, "_corr"))))
}

compare_body <- function(tab) {                    # Schritt 4: Wer ist genauer und kalibriert?
  t2 <- tab == "t2"
  tagList(
    ctl_bar(tab, if (t2) radioButtons("t2_g", "Einfluss-Funktion g", c("linear" = "lin", "Schwelle" = "thr"), selected = "lin", inline = TRUE)),
    p(class = "sim-read", "Ratio = Wurzel-MSE des log-Quantils relativ zur gewählten Referenz (< 1 = besser). „vorn“ = 95-%-Bootstrap-Intervall komplett unter 1, „hinten“ = komplett über 1."),
    sec("4.1", "#16A085", "Genauigkeit – Wer liegt näher am wahren VaR als die Referenz?",
        cols3(tab, function(k) tagList(plotOutput(oid("acc", tab, k), height = "300px"), tableOutput(oid("acct", tab, k)))),
        deut(paste0("d_", tab, "_acc"))),
    sec("4.2", "#2980B9", "Zeitverlauf – Folgt die Methode dem wahren Risiko (VaR, σ, ξ)?",
        cols3(tab, function(k) plotOutput(oid("line", tab, k), height = "560px")),
        p(class = "sim-read", "Hellblau: Verlust L; rote Punkte: Verluste über dem wahren (Oracle-)VaR; gestrichelt: unbedingte GPD. σ, ξ gelten für die GPD über dem bedingten 80-%-Quantil (gemeinsame Schwelle τ₀ aller Methoden). ",
          "Oracle-σ und -ξ (schwarz) = ML-Fit einer GPD an die wahren Exceedances über dem bedingten 80-%-Quantil, also pre-asymptotisch: bei t₄ ≈ 0,12 statt 1/ν = 0,25. Bei Regime-DGP C nur näherungsweise (inverse Hazard-Rate der Mischverteilung)."),
        deut(paste0("d_", tab, "_line"))),
    sec("4.3", "#C0392B", "Kalibrierung – Stimmt die Überschreitungsquote?",
        cols3(tab, function(k) plotOutput(oid("cal", tab, k), height = "300px")),
        p(class = "sim-read", "Punkt = mittlere Verletzungsrate; gestrichelt = nominal. Gefüllt: höchstens 10 % der Wiederholungen lehnen den Christoffersen-CC-Test ab; leer: mehr."),
        deut(paste0("d_", tab, "_cal")))
  )
}

explain_body <- function(tab) {                    # Schritt 5: Warum funktioniert es?
  t2 <- tab == "t2"
  tagList(
    div(class = "sim-ctl", layout_columns(col_widths = c(4, 4, 4), fill = FALSE,
                                          selectInput(paste0(tab, "_imp"), "Methode für Interpretierbarkeit", IMP_M[[tab]], selected = IMP_M[[tab]][1]),
                                          if (t2) radioButtons("t2_g5", "Einfluss-Funktion g", c("linear" = "lin", "Schwelle" = "thr"), selected = "lin", inline = TRUE),
                                          p(class = "sim-read", "Die Auswahl der Methoden im Effekt-Plot stammt aus Schritt 4 (gleiche Reiter-Variante)."))),
    sec("5.1", "#D35400", "Wichtigkeit – Welche Kovariaten nutzt die Methode?",
        cols3(tab, function(k) plotOutput(oid("imp", tab, k), height = "300px")),
        p(class = "sim-read", "Permutations-Importance: Anstieg des log-Quantil-RMSE zum Oracle, wenn die Variable vermischt wird.")),
    if (t2) sec("5.2", "#D35400", "Effekt – Wird der wahre Einfluss von X1 rekonstruiert?",
                cols3(tab, function(k) plotOutput(oid("eff", tab, k), height = "260px")),
                p(class = "sim-read", "Einfluss von X1 auf das log-Quantil (zentriert) gegen die Wahrheit.")),
    sec("5.3", "#D35400", "Gelernte Struktur – Wie sehen Parameter, Auswahl und Regeln aus?",
        cols3(tab, function(k) tagList(
          p(class = "sim-read", "GARCH-EVT: geschätzte Parameter (Mittel ± Sd) vs. Wahrheit"), tableOutput(oid("gpar", tab, k)),
          if (t2) tagList(p(class = "sim-read", "GARCH-EVT-L1: Koeffizienten (Mittel ± Sd) vs. wahres g"), plotOutput(oid("l1", tab, k), height = "230px")),
          p(class = "sim-read", "EGAM: ξ̂ und log σ̂ über dem Glättungsmerkmal I3 (Volatilität)"), plotOutput(oid("egam", tab, k), height = "260px"),
          p(class = "sim-read", textOutput(oid("treehead", tab, k), inline = TRUE)),
          verbatimTextOutput(oid("tree", tab, k)), tableOutput(oid("phase", tab, k)))),
        deut(paste0("d_", tab, "_int")))
  )
}

sim_ui_build <- function() {                       # 2 · Simulation bauen
  if (is.null(SIM)) return(need_sim("2 · Simulation bauen"))
  navset_pill(
    nav_panel("Versuchsaufbau & Validierung",
              sec("2.1", "#6c757d", "Versuchsaufbau – Welche Methode sieht welche Information?", tableOutput("sim_design"), p(class = "sim-read", textOutput("sim_meta", inline = TRUE))),
              sec("2.2", "#2980B9", "Kovariaten – Was ist intern (F_int), was extern (F_ext)?",
                  tableOutput("sim_cov"),
                  p(class = "sim-read", "F_int gibt es in T1 und T2. F_ext gibt es nur in T2 (16 simulierte Variablen, nicht aus den Verlusten berechnet). ",
                    "Der T2-Vergleich zeigt, ob F_ext über die eigene Verlusthistorie hinaus etwas bringt.")),
              sec("2.5", "#8E44AD", "DGP-Validierung – Treffen die simulierten Daten die Tail-Eigenschaften der echten Daten?", tableOutput("sim_valid"), deut("sim_d_valid"))),
    nav_panel("T1 · DGP (interne Information)", build_body("t1")),
    nav_panel("T2 · DGP (+ externe Kovariaten)", build_body("t2")))
}

sim_ui_compare <- function() {                     # 4 · Methoden vergleichen
  if (is.null(SIM)) return(need_sim("4 · Methoden vergleichen"))
  navset_pill(nav_panel("T1 · interne Information", compare_body("t1")), nav_panel("T2 · + externe Kovariaten", compare_body("t2")))
}

sim_ui_explain <- function() {                     # 5 · Verstehen, warum
  if (is.null(SIM)) return(need_sim("5 · Verstehen, warum"))
  navset_pill(nav_panel("T1 · interne Information", explain_body("t1")), nav_panel("T2 · + externe Kovariaten", explain_body("t2")))
}

sim_ui_robust <- function() {                      # 7 · Robustheit prüfen (Simulationsteil)
  if (is.null(SIM)) return(need_sim("7 · Robustheit prüfen"))
  tagList(
    sec("7.1", "#16A085", "Mehr Daten – Ändert sich das Bild bei n_train = 5000 statt 2000 (DGP A)?",
        p(class = "sim-read", "Zeigt, ob eine Lücke zu GARCH-EVT an der Stichprobengröße liegt. Referenz, τ und Methoden wie in Schritt 4 (T1)."),
        plotOutput("sim_p_5000", height = "300px"), uiOutput("sim_d_5000")),
    sec("7.2", "#8E44AD", "Strukturbruch – Was passiert, wenn sich die Kovariaten-Korrelation ändert?",
        p(class = "sim-read", "Siehe Schritt 4, T2, Fall c (ρc springt von 0,2 auf 0,8 am Trainingsende). Zusammenfassung folgt hier.")),
    sec("7.3", "#6c757d", "Teilperioden – Gilt es in Ruhe und Krise gleichermaßen?",
        p(class = "text-muted", "Folgt, sobald die Anwendung auf echte Daten (Schritt 6) steht.")),
    sec("7.4", "#6c757d", "Indexvergleich – Hängt es vom Markt ab?",
        p(class = "text-muted", "Folgt, sobald die Anwendung auf echte Daten (Schritt 6) steht.")),
    sec("7.5", "#6c757d", "Importance ohne Wahrheit – Sind die genutzten Kovariaten plausibel?",
        p(class = "text-muted", "Folgt, sobald die Anwendung auf echte Daten (Schritt 6) steht.")))
}

# ---- Server -----------------------------------------------------------------------
sim_server <- function(input, output, session) {
  if (is.null(SIM)) return(invisible())
  ul <- function(x) tags$ul(lapply(x[nzchar(x)], function(s) tags$li(HTML(s))))
  # g-Auswahl existiert auf Seite 4 (t2_g) und 5 (t2_g5): synchron halten
  observeEvent(input$t2_g5, if (!identical(input$t2_g, input$t2_g5)) updateRadioButtons(session, "t2_g", selected = input$t2_g5), ignoreInit = TRUE)
  observeEvent(input$t2_g,  if (!identical(input$t2_g, input$t2_g5)) updateRadioButtons(session, "t2_g5", selected = input$t2_g), ignoreInit = TRUE)
  shiny_need <- function(ok, msg) shiny::validate(shiny::need(ok, msg))


  # ---- Penalisierung
  if (!is.null(PEN)) {
    pen_tau <- reactive(as.numeric(input$pen_tau))
    pen_d <- function(m) { d <- PEN$summ[PEN$summ$method == m & abs(PEN$summ$tau - pen_tau()) < 1e-9, ]; d$lab <- cell_lab(d$cell); d }
    # Referenzlinien: Methoden ohne Strafe + die anderen Methoden in ihrer Standardeinstellung (ERF: λ = 1, L1: lambda.min, EGAM: "ts")
    ref_lines <- function(cells, own) {
      S <- PEN$summ[abs(PEN$summ$tau - pen_tau()) < 1e-9 & PEN$summ$cell %in% cells, ]
      keep <- (S$pen_lab == "keine Strafe") | (S$method == "ERF" & S$pen_lab == "1") | (S$method == "GARCH-EVT-L1" & S$pen_lab == "lambda.min") |
        (S$method == "EGAM" & grepl("ts", S$pen_lab, fixed = TRUE))
      r <- S[keep & S$method != own, ]; r$lab <- cell_lab(r$cell); r
    }
    output$pen_erf <- renderPlot({
      d <- pen_d("ERF"); shiny::validate(shiny::need(nrow(d) > 0, "Keine ERF-Daten."))
      d$x <- factor(d$pen_lab, levels = unique(d$pen_lab[order(d$pen)]))
      ggplot(d, aes(x, rmse, group = 1)) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = PAL_B[["ERF"]], alpha = 0.15) +
        geom_line(aes(colour = "ERF")) + geom_point(aes(colour = "ERF")) +
        geom_hline(data = ref_lines(unique(d$cell), "ERF"), aes(yintercept = rmse, colour = method), linetype = "dashed") +
        scale_colour_manual(values = PAL_B, name = NULL) + facet_wrap(~lab, scales = "free_y", nrow = 1) +
        labs(x = "λ (Formstrafe)", y = "√MISE (log-Quantil)") + THEME + theme(legend.position = "bottom")
    })
    output$pen_d_erf <- renderUI({
      d <- pen_d("ERF"); if (!nrow(d)) return(NULL)
      l <- vapply(unique(d$cell), function(cc) { x <- d[d$cell == cc, ]; x <- x[order(x$pen), ]
      b <- x[which.min(x$rmse), ]; r0 <- x$rmse[x$pen == 0]
      sprintf("<b>%s:</b> Minimum bei λ = %s (√MISE %s, %+.1f %% gegenüber λ = 0). Spanne über alle λ: %s–%s.", cell_lab(cc), b$pen_lab, f2(b$rmse, 3),
              100 * (b$rmse / r0 - 1), f2(min(x$rmse), 3), f2(max(x$rmse), 3)) }, "")
      ul(c(l, "Flache Kurve: die Strafe bestimmt den Quantilfehler kaum, denn dieser kommt fast ganz vom Schwellenquantil q₀, nicht von ξ. Eine Wirkung auf die Form selbst steht im ξ-Panel des Zeitverlaufs.",
           "Im ERF-Paper hat die Strafe vor allem bei sehr hohen Quantilen (τ ≥ 0,995) Einfluss; hier sind die Niveaus niedriger."))
    })
    output$pen_l1 <- renderPlot({
      d <- pen_d("GARCH-EVT-L1"); shiny::validate(shiny::need(nrow(d) > 0, "Keine L1-Daten (nur T2)."))
      path <- d[d$pen_lab == "Pfad", ]; pts <- d[d$pen_lab %in% c("lambda.min", "lambda.1se"), ]
      ggplot(path, aes(pen, rmse)) + geom_ribbon(aes(ymin = lo, ymax = hi), fill = PAL_B[["GARCH-EVT-L1"]], alpha = 0.2) +
        geom_line(aes(colour = "GARCH-EVT-L1")) + geom_point(aes(colour = "GARCH-EVT-L1"), size = 1) +
        geom_point(data = pts, aes(pen, rmse, shape = pen_lab), size = 3.2, colour = "#0072B2") +
        geom_hline(data = ref_lines(unique(d$cell), "GARCH-EVT-L1"), aes(yintercept = rmse, colour = method), linetype = "dashed") +
        scale_colour_manual(values = PAL_B, name = NULL) + scale_shape_manual(values = c(lambda.min = 17, lambda.1se = 18), name = NULL) +
        facet_wrap(~lab, scales = "free_y", nrow = 1) +
        labs(x = "log10(λ / λmax)   (links: starke Strafe)", y = "√MISE (log-Quantil)") + THEME + theme(legend.position = "bottom")
    })
    output$pen_d_l1 <- renderUI({
      d <- pen_d("GARCH-EVT-L1"); if (!nrow(d)) return(NULL)
      l <- vapply(unique(d$cell), function(cc) { x <- d[d$cell == cc, ]; p <- x[x$pen_lab == "Pfad", ]; b <- p[which.min(p$rmse), ]
      mn <- x[x$pen_lab == "lambda.min", ]; se <- x[x$pen_lab == "lambda.1se", ]
      sprintf("<b>%s:</b> Optimum auf dem Pfad bei log10(λ/λmax) = %s (√MISE %s). lambda.min: %s, lambda.1se: %s.", cell_lab(cc), f2(b$pen, 1), f2(b$rmse, 3),
              if (nrow(mn)) f2(mn$rmse, 3) else "–", if (nrow(se)) f2(se$rmse, 3) else "–") }, "")
      ul(c(l, "Liegt lambda.min nahe am Pfad-Minimum, ist die Kreuzvalidierung als Strafwahl angemessen. Ist lambda.1se (stärker) kaum schlechter, genügt die sparsamere Variante und es werden weniger Rauschvariablen gewählt."))
    })
    output$pen_egam <- renderPlot({
      d <- pen_d("EGAM"); shiny::validate(shiny::need(nrow(d) > 0, "Keine EGAM-Daten."))
      d$x <- factor(d$pen_lab, levels = c("konstant (volle Strafe)", "Smooth \"ts\" (REML, schrumpfbar)", "Smooth \"tp\" (REML)"))
      ggplot(d, aes(x, rmse)) + geom_pointrange(aes(ymin = lo, ymax = hi, colour = "EGAM")) +
        geom_hline(data = ref_lines(unique(d$cell), "EGAM"), aes(yintercept = rmse, colour = method), linetype = "dashed") +
        scale_colour_manual(values = PAL_B, name = NULL) + facet_wrap(~lab, scales = "free_y", nrow = 1) +
        scale_x_discrete(labels = c("konstant", "ts", "tp")) +
        labs(x = "ξ-Modell", y = "√MISE (log-Quantil)") + THEME + theme(legend.position = "bottom")
    })
    output$pen_d_egam <- renderUI({
      d <- pen_d("EGAM"); if (!nrow(d)) return(NULL)
      l <- vapply(unique(d$cell), function(cc) { x <- d[d$cell == cc, ]; b <- x[which.min(x$rmse), ]
      sprintf("<b>%s:</b> bestes ξ-Modell: <b>%s</b> (√MISE %s; Spanne %s–%s).", cell_lab(cc), b$pen_lab, f2(b$rmse, 3), f2(min(x$rmse), 3), f2(max(x$rmse), 3)) }, "")
      ul(c(l, "Ist „konstant“ nicht schlechter als die Smooths, trägt der ξ-Smooth keine Genauigkeit (bei A, B, T2 konstantes wahres ξ erwartet). Ist „tp“ schlechter als „ts“, bringt der unbestrafte lineare Anteil nur Rauschen."))
    })
  }


  # ---- Schwelle tau0
  if (!is.null(THR)) {
    thr_d <- reactive({ d <- THR$summ[abs(THR$summ$tau - as.numeric(input$thr_tau)) < 1e-9, ]; d$lab <- cell_lab(d$cell); d })
    output$thr_plot <- renderPlot({
      d <- thr_d(); shiny::validate(shiny::need(nrow(d) > 0, "Keine Daten."))
      ggplot(d, aes(tau0, rmse, colour = method, fill = method)) +
        geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.12, colour = NA) + geom_line() + geom_point(size = 1.6) +
        scale_colour_manual(values = PAL_B, name = NULL) + scale_fill_manual(values = PAL_B, guide = "none") +
        scale_x_continuous(breaks = sort(unique(d$tau0))) + facet_wrap(~lab, scales = "free_y", nrow = 1) +
        labs(x = "Schwelle τ₀", y = "√MISE (log-Quantil)") + THEME + theme(legend.position = "bottom")
    })
    output$thr_d <- renderUI({
      d <- thr_d(); if (!nrow(d)) return(NULL)
      l <- unlist(lapply(unique(d$cell), function(cc) {
        x <- d[d$cell == cc, ]
        b <- do.call(rbind, lapply(split(x, x$method), function(m) m[which.min(m$rmse), ]))
        sprintf("<b>%s:</b> bestes τ₀ je Methode – %s.", cell_lab(cc), paste0(b$method, " ", f2(b$tau0, 2), " (", f2(b$rmse, 2), ")", collapse = ", "))
      }))
      ul(c(l, "Ähnliche Werte bei 0,8 und 0,9 bedeuten: Die Schwellenwahl entscheidet das Ranking nicht. Ein Einbruch bei 0,95 liegt meist an zu wenigen Exceedances (n_train = 2000 ergibt rund 100)."))
    })
  }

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
  output$sim_meta <- renderText(sprintf("%d Wiederholungen je Zelle · n_test = %d · τ₀ = 0,8 für alle Methoden · erzeugt am %s · GBEX noch nicht enthalten.",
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
    shiny::validate(shiny::need(nrow(d) > 0, "Ratios brauchen mindestens 5 Wiederholungen."))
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
    need_ratio <- function(d) shiny::validate(shiny::need(any(is.finite(d$ratio[d$method != ref()])), "Ratios und Intervalle brauchen mindestens 5 Wiederholungen (N_REP)."))
    nom <- reactive(1 - tau())
    THEME_S <- function() THEME + theme(legend.position = "none")

    for (k in keys) local({
      k <- k; id <- function(kind) oid(kind, tab, k)

      output[[id("eq")]] <- renderUI(eq_html(tab, k, g()))

      if (tab == "t2") {
        output[[id("corr")]] <- renderPlot({
          cr <- SIM$corr[[cell(k)]]; shiny::validate(shiny::need(!is.null(cr), "Keine Korrelationsdaten."))
          mk <- function(M, lab) { d <- expand.grid(i = colnames(M), j = rownames(M)); d$r <- as.vector(M); d$per <- lab; d }
          d <- rbind(mk(cr$tr, "Training"), mk(cr$te, "Test")); d$per <- factor(d$per, c("Training", "Test"))
          d$i <- factor(d$i, colnames(cr$tr)); d$j <- factor(d$j, rev(rownames(cr$tr)))
          ggplot(d, aes(i, j, fill = r)) + geom_tile() + geom_text(aes(label = sprintf("%.1f", r)), size = 2) +
            scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", limits = c(-1, 1), guide = "none") +
            facet_wrap(~per) + labs(x = NULL, y = NULL) + THEME + theme(axis.text = element_text(size = 6))
        })
        output[[id("roll")]] <- renderPlot({
          r <- SIM$roll[SIM$roll$cell == cell(k), ]; shiny::validate(shiny::need(nrow(r) > 0, "Keine Daten."))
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
        d <- SIM$imp[SIM$imp$cell == cell(k) & SIM$imp$method == impm(), ]; shiny::validate(shiny::need(nrow(d) > 0, "Für diese Methode nicht verfügbar."))
        d$var <- factor(d$var, levels = rev(unique(c(paste0("I", 1:8), paste0("X", 1:16))))); d$typ <- type_var(as.character(d$var))
        ggplot(d, aes(mean, var, fill = typ)) + geom_col() + geom_linerange(aes(xmin = mean - sd, xmax = mean + sd), colour = "grey30") +
          scale_fill_manual(values = PAL_T, name = NULL) + labs(x = "Δ RMSE(log-Quantil)", y = NULL) + THEME +
          theme(legend.position = "bottom", axis.text.y = element_text(size = 7))
      })

      if (tab == "t2") {
        output[[id("eff")]] <- renderPlot({
          d <- SIM$pd[SIM$pd$cell == cell(k) & SIM$pd$method %in% meth(), ]; shiny::validate(shiny::need(nrow(d) > 0, "Keine Effekt-Daten für die gewählten Methoden."))
          tr <- d[!duplicated(d$x), c("x", "truth")]
          ggplot(d, aes(x, est, colour = method)) + geom_line(linewidth = 0.7) +
            geom_line(data = tr, aes(x, truth), inherit.aes = FALSE, colour = "black", linetype = "dashed", linewidth = 0.9) +
            scale_colour_manual(values = PAL_M, name = NULL) +
            labs(x = "X1 (t−1)", y = "Effekt auf log-Quantil", caption = "schwarz gestrichelt: Wahrheit (g/2)") + THEME + theme(legend.position = "bottom")
        })
        output[[id("l1")]] <- renderPlot({
          d <- SIM$l1[SIM$l1$cell == cell(k), ]; shiny::validate(shiny::need(nrow(d) > 0, "GARCH-EVT-L1 nicht gelaufen."))
          d$var <- factor(d$var, levels = paste0("X", 1:16)); d$typ <- type_var(as.character(d$var))
          ggplot(d, aes(var, mean, colour = typ)) + geom_hline(yintercept = 0, colour = "grey60") +
            geom_pointrange(aes(ymin = mean - sd, ymax = mean + sd), size = 0.3) +
            geom_point(aes(y = truth), shape = 18, size = 2.6, colour = "black", na.rm = TRUE) +
            scale_colour_manual(values = PAL_T, name = NULL) + labs(x = NULL, y = "Koeffizient (log-Link)", caption = "◆ wahrer Wert (nur bei linearem g)") +
            THEME + theme(legend.position = "none", axis.text.x = element_text(size = 6, angle = 90))
        })
      }

      output[[id("gpar")]] <- renderTable({
        d <- SIM$gpar[SIM$gpar$cell == cell(k), ]; shiny::validate(shiny::need(nrow(d) > 0, "Keine Parameter."))
        lab <- c(mu = "μ", ar1 = "φ", omega = "ω", alpha1 = "α", beta1 = "β", persist = "α+β")
        data.frame(Parameter = lab[as.character(d$par)], `Schätzung (Mittel ± Sd)` = sprintf("%s ± %s", f2(d$mean, 3), f2(d$sd, 3)),
                   Wahrheit = ifelse(is.na(d$truth), "–", f2(d$truth, 3)), check.names = FALSE)
      }, striped = TRUE)

      output[[id("egam")]] <- renderPlot({
        d <- SIM$egam[SIM$egam$cell == cell(k), ]; shiny::validate(shiny::need(nrow(d) > 0, "EGAM nicht gelaufen."))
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
        t <- tr_(); shiny::validate(shiny::need(!is.null(t), ""))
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
           "<b>ξ-Panel:</b> Bei A, B und T2 ist das wahre ξ konstant (flache Oracle-Linie), Schwanken der Methoden ist Schätzrauschen. Die Oracle-Linie ist das pre-asymptotische ξ der GPD-Anpassung bei der gemeinsamen Schwelle 80 %, nicht 1/ν. Nur bei C variiert ξ wirklich (näherungsweise Oracle).",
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
#   2) Seiten einhängen: sim_ui_build(), pen_body(), sim_ui_compare(), sim_ui_explain(), sim_ui_robust() (siehe app.R)
#   3) am Anfang von server():              sim_server(input, output, session)
# =============================================================================
