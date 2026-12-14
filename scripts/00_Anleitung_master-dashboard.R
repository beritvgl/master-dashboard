# =============================================================================
#  ANLEITUNG: master-dashboard (Shinylive-App auf GitHub Pages)      Stand: 07.12.2026
# =============================================================================
#  NICHT komplett sourcen! Zeilen einzeln ausführen (Cmd + Enter).
#  Alle Blöcke sind in if (FALSE) { } gepackt, damit nichts aus Versehen läuft.
#
#  Wo wird was ausgeführt?
#    [R]        = RStudio-Konsole (bzw. Cmd + Enter in dieser Datei)
#    [Terminal] = RStudio -> Tab "Terminal" (neben "Console") ODER Mac-Terminal.
#                 !! git-Befehle NIE in der R-Konsole: dort kann git nicht nach
#                 !! Zugangsdaten fragen ("terminal prompts disabled").
#    [Browser]  = github.com
#    [RStudio]  = Klicken in der RStudio-Oberfläche
#
#  Pfade:
#    Dashboard-Projekt : ~/RProjects/master-dashboard   (öffentlich, GitHub)
#    Masterarbeit      : ~/RProjects/Masterarbeit       (privat)
#    Repo              : https://github.com/beritvgl/master-dashboard
#    Website           : https://beritvgl.github.io/master-dashboard/
#
#  Aufbau dieser Datei:
#    0) Überblick: app/ vs. docs/ + Workflow
#    A) TÄGLICH   : 1 Öffnen · 2 Ergebnisse aktualisieren (Daten, Simulation)
#                   3 Arbeiten/Testen · 4 Bauen · 5 Hochladen · 6 Online prüfen
#    B) ERWEITERN + TROUBLESHOOTING
#    C) EINMALIG  : Rechner/GitHub · Projekt · Makevars · Pages   (alles erledigt)
# =============================================================================


# =============================================================================
# 0) ÜBERBLICK
# =============================================================================
#
#  Ordner          Vergleich LaTeX     Wer bearbeitet?
#  -----------     ---------------     -----------------------------------------
#  app/            .tex  (Quelle)      DU  – app.R, sim_tab.R, helpers.R, data/, content/
#  docs/           .pdf  (fertig)      NUR shinylive::export() – nie von Hand!
#  scripts/        –                   DU  – packages.R, 02_prepare_data.R,
#                                            03_simulation.R, ...
#  R/              –                   DU  – methods.R (Funktionen)
#
#  Wichtige Dateien
#    app/app.R                 Hauptdatei der App (bindet sim_tab.R ein)
#    app/sim_tab.R             Tab "Simulation" (liest app/data/simulation.rds)
#    scripts/03_simulation.R   Simulationsexperiment, läuft NUR lokal (rechenintensiv)
#    app/data/simulation.rds   Ergebnis der Simulation (das liest die App)
#    scripts/simulation_raw.csv  Rohergebnisse je Wiederholung (nur lokal nötig)
#
#  shinylive::export("app", "docs") "kompiliert" app/ zu einer fertigen
#  Website in docs/. GitHub Pages zeigt genau docs/ an.
#
#  WORKFLOW
#  --------
#  1. RECHNEN     (nur bei neuen Daten/Simulation, lokal, siehe A2)
#                 └─ schreibt app/data/*.rds
#
#  2. ARBEITEN    app/app.R, app/sim_tab.R bearbeiten
#                 └─ testen:  shiny::runApp("app")          (lokal, schnell)
#
#  3. BAUEN       shinylive::export("app", "docs")           (app/ → docs/)
#                 └─ optional testen: httpuv::runStaticServer("docs")
#
#  4. HOCHLADEN   Commit + Push                              (alles → GitHub)
#
#  5. ONLINE      GitHub Pages zeigt docs/ als Website an
#
#  !! Bauen vergessen = Website zeigt alten Stand, auch wenn app/ neu ist !!
#  !! Die App rechnet NIE selbst: Simulation + Daten immer vorher lokal erzeugen !!
# =============================================================================


# =============================================================================
#  A) TÄGLICH
# =============================================================================

# -----------------------------------------------------------------------------
# A1) PROJEKT ÖFFNEN
# -----------------------------------------------------------------------------
if (FALSE) {

  # [RStudio] File -> Open Project ->
  #           ~/RProjects/master-dashboard/master-dashboard.Rproj
  #           (renv lädt automatisch: "Project ... loaded")

  # [RStudio] Git-Tab -> "Pull" (blauer Pfeil), falls woanders geändert wurde
  #   oder [Terminal]:  git pull

  # [R] Nur bei Paket-Problemen:
  renv::status()
}


# -----------------------------------------------------------------------------
# A2) ERGEBNISSE AKTUALISIEREN (nur wenn neu gerechnet wurde)
# -----------------------------------------------------------------------------
if (FALSE) {

  # --- A2a) Indexdaten + GARCH-Residuen für den Tab "Data" ------------------
  # [R] lädt von Yahoo, schreibt app/data/indices.rds; Zeitraum oben im Skript
  source("scripts/02_prepare_data.R")

  # --- A2b) Backtest-Ergebnisse (Tab "Ergebnisse") --------------------------
  # Variante A: Rechnen im Projekt "Masterarbeit" (empfohlen)
  #   1. [RStudio] Masterarbeit öffnen, Rechenskript laufen lassen,
  #                Ergebnis als results.rds speichern
  #   2. [R] ins Dashboard kopieren:
  file.copy("~/RProjects/Masterarbeit/results.rds",
            "~/RProjects/master-dashboard/app/results.rds",
            overwrite = TRUE)

  # Variante B: Rechnen hier im Dashboard-Projekt
  source("scripts/01_compute.R")    # schreibt app/results.rds

  # [R] Format prüfen
  res <- readRDS("app/results.rds")
  str(res)                          # Spalten: index, method, date, loss, VaR, tau
  dplyr::count(res, index, method)

  # --- A2c) Simulation (Tab "Simulation") -----------------------------------
  # Immer in DIESER Reihenfolge, nie gleich mit 100 Wiederholungen starten:
  #
  # 1. [R] Nur DGP-Validierung (schnell, ~1-2 Min.): prüft sd, ξ, θ, Oracle-Raten
  #        Endet absichtlich mit "Error: ONLY_VALIDATE: fertig" – das ist normal.
  Sys.setenv(ONLY_VALIDATE = 1); source("scripts/03_simulation.R")
  Sys.unsetenv("ONLY_VALIDATE")
  #
  # 2. [R] Kurztest mit 5 Wiederholungen (ab 5 gibt es Konfidenzintervalle).
  #        Meldungen "Zelle ...: Fehler" im Log lesen: eine Methode ist dann
  #        abgestürzt und fehlt in den Plots.
  Sys.setenv(N_REP = 100); source("scripts/03_simulation.R")
  shiny::runApp("app")              # Tab "Simulation" ansehen
  #
  # 3. Erst wenn 2. sauber ist: Vollauf mit 100 Wiederholungen IM HINTERGRUND
  #    [Terminal] (Mac-Terminal oder RStudio-Terminal, im Projektordner):
  #       N_REP=100 CORES=3 nohup Rscript scripts/03_simulation.R > scripts/sim_log.txt 2>&1 &
  #       tail -f scripts/sim_log.txt        # Fortschritt ansehen (Stop: Ctrl + C)
  #       pkill -f 03_simulation.R           # Lauf abbrechen
  #    Der Rechner darf in der Zeit nicht schlafen (Systemeinstellungen -> Energie).
  #    Ergebnis: app/data/simulation.rds (wird erst am Ende geschrieben!)
  #
  # Optional: EQRN mit aufnehmen (braucht torch):  USE_EQRN=1 vor den Befehl setzen.
  # Nach einer Änderung an Parametern/DGPs immer wieder bei 1. beginnen.
}


# -----------------------------------------------------------------------------
# A3) ARBEITEN + LOKAL TESTEN                                   (app/ bearbeiten)
# -----------------------------------------------------------------------------
if (FALSE) {

  # [RStudio] app/app.R bzw. app/sim_tab.R öffnen und bearbeiten

  # [R] App starten (öffnet Fenster/Browser; Stop: rotes Stop-Schild oder Esc)
  shiny::runApp("app")

  # Falls app/app.R noch fehlt: Test-App anlegen
  if (!file.exists("app/app.R")) writeLines(c(
    'library(shiny)',
    'ui <- fluidPage(h3("master-dashboard läuft"))',
    'server <- function(input, output) {}',
    'shinyApp(ui, server)'
  ), "app/app.R")
}


# -----------------------------------------------------------------------------
# A4) BAUEN                                                       (app/ → docs/)
# -----------------------------------------------------------------------------
if (FALSE) {

  # [R] App in Website umwandeln
  shinylive::export("app", "docs")
  file.create("docs/.nojekyll")     # verhindert, dass GitHub Dateien ausfiltert

  # [R] Optional: so testen, wie sie online läuft (langsamer Start = normal)
  httpuv::runStaticServer("docs")   # Link im Browser öffnen; Stop: Esc

  # [R] Nur falls neue Pakete dazukamen:
  renv::snapshot()
}


# -----------------------------------------------------------------------------
# A5) HOCHLADEN                                              (alles → GitHub)
# -----------------------------------------------------------------------------
#  EINE der beiden Varianten:
#
#  [RStudio] Git-Tab -> alle Dateien anhaken -> "Commit"
#            -> Nachricht (z. B. "Update Simulation") -> "Commit"
#            -> "Push" (grüner Pfeil)
#
#  [Terminal]  (NICHT die R-Konsole!)
#    cd ~/RProjects/master-dashboard
#    git add .
#    git commit -m "Update Simulation"
#    git push
#
#  Schlägt der Push mit Auth-Fehler fehl -> B2 "Push abgelehnt".
#  Was NICHT ins Repo soll (öffentlich!): scripts/simulation_raw.csv und
#  scripts/sim_log.txt, falls groß oder unerwünscht -> in .gitignore eintragen.


# -----------------------------------------------------------------------------
# A6) ONLINE PRÜFEN
# -----------------------------------------------------------------------------
#  [Browser] Repo -> Tab "Actions": "pages build and deployment"
#            gelber Punkt = läuft, grüner Haken = fertig (1–2 Min.)
#  [Browser] https://beritvgl.github.io/master-dashboard/
#            ggf. Cmd + Shift + R (Cache umgehen)


# =============================================================================
#  B) ERWEITERN + TROUBLESHOOTING
# =============================================================================

# -----------------------------------------------------------------------------
# B1) ERWEITERN
# -----------------------------------------------------------------------------
#  Neue Methode : Funktion in R/methods.R + Eintrag in METHODS-Liste
#                 -> A2 -> A3 -> A4 -> A5
#  Neue Simulationsmethode: in scripts/03_simulation.R eine m_xxx()-Funktion
#                 (liefert Q, xi, sc und optional pred(F, tau)) + add(...) in
#                 run_rep() + Farbe in PAL_M (app/sim_tab.R)  -> A2c -> A4 -> A5
#  Neuer Index  : in INDICES in scripts/01_compute.R ergänzen
#                 -> A2 -> A3 -> A4 -> A5
#  Neues Paket  : in scripts/packages.R in passende Liste eintragen
#                 -> [R] source("scripts/packages.R")
#                 Für die APP nur webR-fähige Pakete! Prüfen mit:
#                 "paket" %in% rownames(available.packages(repos = "https://repo.r-wasm.org/"))
#                 Die SIMULATION (scripts/03_simulation.R) läuft lokal und darf
#                 beliebige Pakete nutzen (rugarch, grf, evgam, glmnet, quantreg,
#                 rpart, ...). Die App liest nur die fertige simulation.rds
#                 und braucht dafür nur ggplot2/bslib/shiny.
#
#  Wann source("scripts/packages.R")?
#    - neues Paket eingetragen
#    - Fehler "there is no package called ..."
#    - Projekt auf neuem Rechner (alternativ renv::restore())
#    NICHT beim Öffnen, Rechnen, Testen oder Publishen.


# -----------------------------------------------------------------------------
# B2) TROUBLESHOOTING
# -----------------------------------------------------------------------------
#  Website zeigt alten Stand          -> A4 (export) vergessen?
#                                        Actions fertig? Cmd + Shift + R
#  Website leer / 404                 -> Settings -> Pages: main + /docs gesetzt?
#                                        docs/index.html vorhanden + gepusht?
#  "App dir must contain app.R"       -> app/app.R fehlt (A3)
#  Konsole zeigt "Browse[1]>" /       -> Debug-Modus: Q + Enter
#   "Called from: ..."
#  "there is no package called ..."  -> [R] source("scripts/packages.R")
#                                        oder gezielt install.packages("evgam")
#  Tab "Simulation" leer /            -> app/data/simulation.rds fehlt: A2c.
#   "Noch keine Ergebnisse"              Nach dem Lauf App neu starten / neu bauen.
#  Simulation: Ratios/Intervalle fehlen -> N_REP < 5 (Bootstrap braucht >= 5).
#  Simulation: Methode fehlt im Plot   -> im Log nach "Zelle ... Methode: Fehler" suchen.
#  evgam-Warnung "Hessian not          -> harmlos, solange Ergebnisse kommen.
#   numerically positive definite"
#  "unused argument (need(...))"       -> eigene Funktion "validate" überdeckt
#                                        shiny::validate; nicht so benennen.
#  Kompilierfehler                    -> ~/.R/Makevars prüfen (C3)
#   ("C++ standard too old",
#    "unique_lock requires template")
#
#  Push abgelehnt / "Invalid username or token" / "Authentication failed"
#                                     -> Token abgelaufen oder ungültig.
#                                        1. [R]  usethis::create_github_token()
#                                           (Browser: Token erzeugen, kopieren;
#                                            Scopes: repo, workflow, user, gist)
#                                        2. [R]  gitcreds::gitcreds_set()
#                                           (neuen Token einfügen; ersetzt den alten)
#                                        3. [R]  usethis::git_sitrep()  (Check)
#                                        4. [Terminal]  git push
#  "could not read Username ...       -> git push wurde in der R-KONSOLE ausgeführt.
#   terminal prompts disabled"           Stattdessen RStudio-Tab "Terminal" nutzen
#                                        (oder RStudio-Git-Tab -> Push).
#  Token versehentlich geteilt        -> SOFORT widerrufen:
#                                        github.com -> Settings -> Developer settings
#                                        -> Personal access tokens -> Delete
#                                        dann neu erzeugen + gitcreds::gitcreds_set()
#  "fatal: not a git repository"      -> Terminal im falschen Ordner:
#                                        cd ~/RProjects/master-dashboard
#  Allgemeiner Git-/GitHub-Check      -> usethis::git_sitrep()


# =============================================================================
#  C) EINMALIG  (alles erledigt ✓ – nur zum Nachschlagen / neuer Rechner)
# =============================================================================

# -----------------------------------------------------------------------------
# C1) Rechner + GitHub einrichten                               (erledigt ✓)
# -----------------------------------------------------------------------------
if (FALSE) {

  # [Terminal] Git vorhanden?
  #   git --version

  # [R] Werkzeuge global installieren (außerhalb eines renv-Projekts)
  install.packages(c("usethis", "gitcreds", "renv"))

  # [R] Git-Identität
  usethis::use_git_config(user.name  = "beritvgl",
                          user.email = "berit@vogelgesang.mobi")

  # [R] -> [Browser]: Token erzeugen
  #      Scopes: repo, workflow, user, gist (Vorauswahl lassen)
  #      Expiration: Datum nach Abgabe; Token sofort kopieren!
  #      !! Token NIE in eine Datei schreiben (Repo ist öffentlich) !!
  usethis::create_github_token()

  # [R] Token einfügen (liegt danach im macOS-Schlüsselbund)
  gitcreds::gitcreds_set()

  # [Terminal] Neue Repos heißen "main" statt "master"
  #   git config --global init.defaultBranch main

  # [R] .DS_Store, .Rhistory etc. global aus allen Repos raushalten
  usethis::git_vaccinate()

  # [Terminal] Größere Pushes erlauben (sonst HTTP 400 bei docs/ mit webR)
  #   git config --global http.postBuffer 524288000

  # [R] Check
  usethis::git_sitrep()
}


# -----------------------------------------------------------------------------
# C2) Projekt anlegen                                           (erledigt ✓)
# -----------------------------------------------------------------------------
if (FALSE) {

  # [R] Neues Projekt -> öffnet neues RStudio-Fenster
  usethis::create_project("~/RProjects/master-dashboard")

  # --- ab hier im NEUEN Fenster (master-dashboard) ---

  # [R] Git + renv
  usethis::use_git()
  renv::init()

  # [Terminal] Branch umbenennen (falls "master")
  #   cd ~/RProjects/master-dashboard
  #   git branch -m master main

  # [R] Ordnerstruktur (R/ existiert schon)
  dir.create("scripts"); dir.create("app"); dir.create("docs")

  # [R] .gitignore (Datei öffnet sich) – Inhalt:
  #     .Rproj.user
  #     .Rhistory
  #     .RData
  #     .httr-oauth
  #     .DS_Store
  #     .quarto
  #     renv/library
  #     data/raw/
  #     scripts/simulation_raw.csv
  #     scripts/sim_log.txt
  usethis::edit_file(".gitignore")

  # [R] ALLE Pakete installieren (vorher C3 erledigen!)
  source("scripts/packages.R")

  # [R] Repo auf GitHub anlegen + verknüpfen (öffentlich)
  #     Auf GitHub vorher NICHTS anlegen – das macht dieser Befehl.
  #     Fragt ggf. nach Commit offener Dateien -> "Yes" wählen.
  usethis::use_github(private = FALSE)
  usethis::git_sitrep()             # "GitHub project": beritvgl/master-dashboard
}


# -----------------------------------------------------------------------------
# C3) Compiler-Einstellungen ~/.R/Makevars                      (erledigt ✓)
# -----------------------------------------------------------------------------
#  Nötig wegen altem Apple clang 12. Inhalt GENAU so (KEINE CXXFLAGS-Zeile!):
#
#     CXX11STD = -std=gnu++17
#     CXX14STD = -std=gnu++17
#     CXX17STD = -std=gnu++17
#     FLIBS =
#
#  Danach: Session -> Restart R
#  Dauerhafte Lösung: Command Line Tools aktualisieren
#     [Terminal] softwareupdate --list   (dann Update installieren)
if (FALSE) {
  readLines("~/.R/Makevars")
  usethis::edit_r_makevars()
}


# -----------------------------------------------------------------------------
# C4) GitHub Pages aktivieren         (einmalig, NACH dem ersten Push von docs/)
# -----------------------------------------------------------------------------
#  [Browser] github.com/beritvgl/master-dashboard
#            -> Settings -> Pages (linke Leiste)
#            -> Source: "Deploy from a branch"
#            -> Branch: main   Ordner: /docs   -> Save
#  Danach live unter https://beritvgl.github.io/master-dashboard/
#
#  Tipp: Repo-Startseite -> rechts "About" -> Zahnrad
#        -> "Use your GitHub Pages website" anhaken -> Link immer sichtbar
