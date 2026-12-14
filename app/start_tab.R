# =============================================================================
#  start_tab.R – Übersicht / Roter Faden (Startseite)
#  Einbinden in app.R:  source("start_tab.R", local = TRUE)  und  nav_panel("Übersicht", start_ui())  als ERSTEN Reiter.
#  Jeder Schritt ist ein aufklappbares Panel (bslib::accordion, mehrere gleichzeitig offen möglich).
# =============================================================================
# Status: "fertig" = steht in der App | "anpassen" = steht, braucht Änderung | "neu" = noch zu bauen
ST_LAB <- c(fertig = "✔ fertig", anpassen = "◐ anpassen", neu = "○ neu")

STEPS <- list(
  list(id = "s1", title = "1 · Echte Daten verstehen", q = "Welche Tail-Eigenschaften soll die Simulation treffen?", tab = "1 · Daten verstehen",
       sim = "–", real = "Überblick, Zeitreihen, Summary-Statistik, Autokorrelation, Tail-Plots (QQ, Hill, Mean-Excess, Extremalindex)",
       rows = list(
         c("Daten", "1.1 Datenüberblick – Welche Indizes und welchen Zeitraum haben wir?", "–", "Tabelle der 8 Indizes", "fertig"),
         c("Daten", "1.2 Zeitreihen – Wie sehen Preise und Renditen aus?", "–", "Preise, Renditen, Verluste", "fertig"),
         c("Verteilung", "1.3 Summary-Statistik – Wie schief und schwerrandig sind die Renditen?", "–", "sd, Schiefe, Kurtosis, Tests je Index", "fertig"),
         c("Abhängigkeit", "1.4 ACF / PACF – Gibt es Autokorrelation und Volatilitätscluster?", "–", "ACF, PACF für Rendite und Betrag", "fertig"),
         c("Tails", "1.5 Tail-Einstellungen & Kennzahlen – Welche Schwelle, welche Tail-Kennzahlen?", "–", "ξ (Hill, biaskorrigiert), θ bei u = 0,8 und 0,95", "fertig"),
         c("Tails", "1.6 Normal-QQ – Weichen die Verluste von der Normalverteilung ab?", "–", "QQ-Plot je Index", "fertig"),
         c("Tails", "1.7 Pareto-QQ – Ist der Rand pareto-artig?", "–", "Pareto-Quantil-Plot", "fertig"),
         c("Tails", "1.8 Hill-Plot – Wie schwer ist der Rand (ξ) und wie stabil gegen die Schwelle?", "–", "ξ̂ gegen u", "fertig"),
         c("Tails", "1.9 Mean-Excess – Ab welcher Schwelle ist eine GPD plausibel?", "–", "Mean-Excess-Plot", "fertig"),
         c("Tails", "1.10 Extremalindex – Wie stark clustern Extreme (θ) und wie stabil gegen die Schwelle?", "–", "θ̂ gegen u", "fertig"),
         c("Tails", "1.11 Exceedances – Wann treten die Überschreitungen auf?", "–", "Exceedances über u, rollierende GPD-Parameter", "fertig"))),
  list(id = "s2", title = "2 · Simulation bauen", q = "Ist der DGP finanzmarkttypisch?", tab = "2 · Simulation bauen",
       sim = "DGP-Tabelle und Gleichungen, Kovariaten (intern/extern), Validierung gegen die Zielwerte aus Schritt 1", real = "–",
       rows = list(
         c("Aufbau", "2.1 Versuchsaufbau – Welche Methode sieht welche Information?", "Tabelle Methode × Informationsmenge", "–", "fertig"),
         c("Kovariaten", "2.2 Kovariaten – Was ist intern (F_int), was extern (F_ext)?", "Tabelle F_int / F_ext", "analoge Tabelle mit echten Kovariaten", "fertig"),
         c("DGP", "2.3 Datenerzeugender Prozess – Was wird in dieser Variante getestet?", "Gleichungen T1 (A, B, C) und T2 (a, b, c)", "–", "fertig"),
         c("DGP", "2.4 Kovariaten-Korrelation – Wie hängen relevante, Köder- und Rauschvariablen zusammen?", "Heatmaps, gleitende Korrelation (nur T2)", "–", "fertig"),
         c("Validierung", "2.5 DGP-Validierung – Treffen die simulierten Daten die Tail-Eigenschaften der echten Daten?", "sd, ξ(95 %), θ gegen Ziel (ξ ≈ 0,34, θ bei gleicher Schwelle und Schätzer)", "(Zielwerte aus Schritt 1)", "anpassen"))),
  list(id = "s3", title = "3 · Methoden einstellen", q = "Welche Hyperparameter fixiere ich?", tab = "3 · Methoden einstellen",
       sim = "Hyperparameter-Tabelle, √MISE gegen ERF-λ, L1-Pfad, EGAM-ξ-Modell, Schwelle τ₀", real = "–",
       rows = list(
         c("Überblick", "3.1 Methoden & Hyperparameter – Was ist wie gesetzt (Quelle: Paper oder eigene Wahl)?", "Methodenbeschreibung, Hyperparameter-Tabelle", "dieselbe, fixiert", "anpassen"),
         c("ERF", "3.2 ERF-Formstrafe λ – Hilft die Strafe auf ξ?", "√MISE gegen λ (0 … 100)", "–", "fertig"),
         c("L1", "3.3 L1-Pfad – Wie viel Regularisierung brauchen die Kovariaten?", "√MISE gegen λ/λmax, lambda.min und lambda.1se", "–", "fertig"),
         c("EGAM", "3.4 EGAM-ξ-Modell – Trägt ein variables ξ etwas bei?", "konstant / ts / tp", "–", "fertig"),
         c("Schwelle", "3.5 Schwelle τ₀ – Wie robust ist das Ergebnis gegen die Schwellenwahl?", "√MISE gegen τ₀ ∈ {0,7; 0,8; 0,9; 0,95}", "–", "fertig"))),
  list(id = "s4", title = "4 · Methoden vergleichen", q = "Wer ist wann genauer und kalibriert?", tab = "4 · Methoden vergleichen",
       sim = "√MISE gegen τ, Ratio zur Referenz, Boxplot, Zeitverlauf mit Oracle, Verletzungsraten", real = "–",
       rows = list(
         c("Genauigkeit", "4.1 Genauigkeit – Wer liegt näher am wahren VaR als die Referenz?", "Ratio mit Bootstrap-Intervall (fertig); √MISE gegen τ und Boxplot (neu)", "–", "anpassen"),
         c("Zeitverlauf", "4.2 Zeitverlauf – Folgt die Methode dem wahren Risiko (VaR, σ, ξ)?", "3 Panels mit Oracle-Linie", "–", "fertig"),
         c("Kalibrierung", "4.3 Kalibrierung – Stimmt die Überschreitungsquote?", "Punkteplot, Kupiec und Christoffersen", "–", "fertig"))),
  list(id = "s5", title = "5 · Verstehen, warum", q = "Lernen die Methoden die richtige Struktur?", tab = "5 · Verstehen, warum",
       sim = "Importance, X1-Effekt gegen Wahrheit, L1-Selektion, Surrogatbaum, ξ-Smooth", real = "–",
       rows = list(
         c("Wichtigkeit", "5.1 Wichtigkeit – Welche Kovariaten nutzt die Methode?", "Permutation Importance gegen bekannte Wahrheit (X1, X2)", "–", "fertig"),
         c("Effekt", "5.2 Effekt – Wird der wahre Einfluss von X1 rekonstruiert? (nur T2)", "geschätzt gegen wahr", "–", "fertig"),
         c("Struktur", "5.3 Gelernte Struktur – Wie sehen Parameter, Auswahl und Regeln aus?", "GARCH-Parameter, L1-Koeffizienten, ξ-Smooth, Surrogatbaum", "–", "fertig"))),
  list(id = "s6", title = "6 · Auf echte Daten anwenden", q = "Hält es ohne Oracle?", tab = "6 · Echte Daten anwenden",
       sim = "–", real = "Verletzungsraten (Kupiec, Christoffersen), |Loss| mit Normalband, Tick-Loss gegen τ, VaR-Verlauf je Index",
       rows = list(
         c("Kalibrierung", "6.1 Verletzungsraten – Wie oft wird der VaR überschritten?", "–", "Punkteplot je Index, Kupiec und Christoffersen", "neu"),
         c("Kalibrierung", "6.2 |Loss| mit Normalband – Ist das Modell kalibriert ohne wahren VaR?", "–", "Boxplot je Methode und τ (Paper Fig. 7)", "neu"),
         c("Genauigkeit", "6.3 Tick-Loss – Wer wird besser bewertet?", "–", "gegen τ und als Ratio je Index, Diebold-Mariano optional", "neu"),
         c("Zeitverlauf", "6.4 VaR-Verlauf – Wie sieht der VaR in Krisen aus?", "–", "je Index mit Überschreitungen, Paper-Fig.-6-Stil", "neu"))),
  list(id = "s7", title = "7 · Robustheit prüfen", q = "Gilt es in Krisen und über Märkte?", tab = "7 · Robustheit",
       sim = "n_train = 5000, Korrelationsbruch", real = "Teilperioden, Indexvergleich, Importance ohne Wahrheit",
       rows = list(
         c("Stichprobe", "7.1 Mehr Daten – Ändert sich das Bild bei n_train = 5000 statt 2000?", "T1-A-5000", "–", "fertig"),
         c("Struktur", "7.2 Strukturbruch – Was passiert, wenn sich die Kovariaten-Korrelation ändert?", "Szenario c (ρ von 0,2 auf 0,8)", "–", "fertig"),
         c("Perioden", "7.3 Teilperioden – Gilt es in Ruhe und Krise gleichermaßen?", "–", "Ergebnis nach Phase", "neu"),
         c("Märkte", "7.4 Indexvergleich – Hängt es vom Markt ab?", "–", "Ergebnis je Index, Bezug zu den Tail-Tabellen", "neu"),
         c("Wichtigkeit", "7.5 Importance ohne Wahrheit – Sind genutzte Kovariaten plausibel?", "–", "Permutation Importance je Index", "neu")))
)

step_table <- function(rows) {
  th <- tags$tr(tags$th("Abschnitt"), tags$th("Plot (Titel – Frage)"), tags$th("Simulation"), tags$th("Echte Daten"), tags$th("Stand"))
  tr <- lapply(rows, function(r) tags$tr(
    tags$td(r[1]), tags$td(r[2]), tags$td(r[3]), tags$td(r[4]),
    tags$td(class = paste0("st-", r[5]), ST_LAB[[r[5]]])))
  tags$table(class = "ov-table", tags$thead(th), tags$tbody(tr))
}

start_ui <- function() {
  n_all <- sum(vapply(STEPS, function(s) length(s$rows), 1L))
  cnt <- table(factor(unlist(lapply(STEPS, function(s) vapply(s$rows, `[`, "", 5))), levels = names(ST_LAB)))
  head_row <- div(class = "ov-grid ov-headrow", div("Schritt (Entscheidung am Ende)"), div("Simulation"), div("Echte Daten"))
  panels <- lapply(STEPS, function(s)
    bslib::accordion_panel(
      title = div(class = "ov-grid",
                  div(tags$b(s$title), tags$br(), tags$span(class = "text-muted", s$q)),
                  div(class = if (s$sim == "–") "text-muted" else NULL, s$sim),
                  div(class = if (s$real == "–") "text-muted" else NULL, s$real)),
      value = s$id,
      p(class = "text-muted small", "Reiter in der App: ", tags$b(s$tab)),
      step_table(s$rows)))
  div(class = "p-3", style = "max-width: 1300px; margin: auto;",
      tags$style(HTML("
      .ov-table { border-collapse: collapse; width: 100%; font-size: .85rem; }
      .ov-table th, .ov-table td { border: 1px solid #dee2e6; padding: 4px 8px; vertical-align: top; }
      .ov-table th { background: #f8f9fa; }
      .st-fertig { color: #1a7f37; white-space: nowrap; } .st-anpassen { color: #b8860b; white-space: nowrap; } .st-neu { color: #6c757d; white-space: nowrap; }
      .ov-grid { display: grid; grid-template-columns: minmax(0, 3fr) minmax(0, 4fr) minmax(0, 4fr); gap: 1rem; width: 100%; font-size: .9rem; text-align: left; }
      .ov-headrow { font-weight: 600; padding: .4rem 3.2rem .4rem 1.25rem; border-bottom: 2px solid #dee2e6; background: #f8f9fa; }
      #ov_acc .accordion-button { padding-right: .8rem; }
      #ov_acc .accordion-title { flex: 1 1 auto; min-width: 0; width: 100%; }
    ")),
      h3("Roter Faden"),
      p("Vom Datensatz über die passende Simulation und die Methodenwahl bis zur Anwendung auf echte Daten. ",
        "Jeder Schritt liefert eine Entscheidung für den nächsten. Zeile aufklappen für die einzelnen Plots."),
      p(class = "text-muted small", sprintf("%d Plots geplant: %d fertig, %d anzupassen, %d neu.", n_all, cnt[["fertig"]], cnt[["anpassen"]], cnt[["neu"]])),
      head_row,
      bslib::accordion(id = "ov_acc", open = FALSE, multiple = TRUE, !!!panels))
}
