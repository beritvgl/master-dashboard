# =============================================================================
#  ANLEITUNG: master-dashboard (Shinylive-App auf GitHub Pages)
# =============================================================================
#  NICHT komplett sourcen! Zeilen einzeln ausführen (Cmd + Enter).
#  Alle Blöcke sind in if (FALSE) { } gepackt, damit nichts aus Versehen läuft.
#
#  Wo wird was ausgeführt?
#    [R]        = RStudio-Konsole (bzw. Cmd + Enter in dieser Datei)
#    [Terminal] = RStudio -> Tab "Terminal" (startet im Projektordner)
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
#    A) TÄGLICH   : 1 Öffnen · 2 Ergebnisse aktualisieren · 3 Arbeiten/Testen
#                   4 Bauen · 5 Hochladen · 6 Online prüfen
#    B) ERWEITERN + TROUBLESHOOTING
#    C) EINMALIG  : Rechner/GitHub · Projekt · Makevars · Pages   (alles erledigt)
# =============================================================================


# =============================================================================
# 0) ÜBERBLICK
# =============================================================================
#
#  Ordner          Vergleich LaTeX     Wer bearbeitet?
#  -----------     ---------------     -----------------------------------------
#  app/            .tex  (Quelle)      DU  – app.R, helpers.R, data/, content/
#  docs/           .pdf  (fertig)      NUR shinylive::export() – nie von Hand!
#  scripts/        –                   DU  – packages.R, 02_prepare_data.R, ...
#  R/              –                   DU  – methods.R (Funktionen)
#
#  shinylive::export("app", "docs") "kompiliert" app/ zu einer fertigen
#  Website in docs/. GitHub Pages zeigt genau docs/ an.
#
#  WORKFLOW
#  --------
#  1. ARBEITEN    app/app.R bearbeiten
#                 └─ testen:  shiny::runApp("app")          (lokal, schnell)
#
#  2. BAUEN       shinylive::export("app", "docs")           (app/ → docs/)
#                 └─ optional testen: httpuv::runStaticServer("docs")
#
#  3. HOCHLADEN   Commit + Push                              (alles → GitHub)
#
#  4. ONLINE      GitHub Pages zeigt docs/ als Website an
#
#  !! Schritt 2 vergessen = Website zeigt alten Stand, auch wenn app/ neu ist !!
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

  # [R] Indexdaten + GARCH-Residuen für den Tab "Data" neu erzeugen
  #     (lädt von Yahoo, schreibt app/data/indices.rds; Zeitraum oben im Skript)
  source("scripts/02_prepare_data.R")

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
}


# -----------------------------------------------------------------------------
# A3) ARBEITEN + LOKAL TESTEN                                   (app/ bearbeiten)
# -----------------------------------------------------------------------------
if (FALSE) {

  # [RStudio] app/app.R öffnen und bearbeiten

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
#            -> Nachricht (z. B. "Update Ergebnisse DAX") -> "Commit"
#            -> "Push" (grüner Pfeil)
#
#  [Terminal]
#    git add .
#    git commit -m "Update Ergebnisse"
#    git push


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
#  Neuer Index  : in INDICES in scripts/01_compute.R ergänzen
#                 -> A2 -> A3 -> A4 -> A5
#  Neues Paket  : in scripts/packages.R in passende Liste eintragen
#                 -> [R] source("scripts/packages.R")
#                 Für die APP nur webR-fähige Pakete! Prüfen mit:
#                 "paket" %in% rownames(available.packages(repos = "https://repo.r-wasm.org/"))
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
#  Kompilierfehler                    -> ~/.R/Makevars prüfen (C3)
#   ("C++ standard too old",
#    "unique_lock requires template")
#  Push abgelehnt / Auth-Fehler       -> Token abgelaufen:
#                                        usethis::create_github_token()
#                                        gitcreds::gitcreds_set()
#  Token versehentlich geteilt        -> SOFORT widerrufen:
#                                        github.com -> Settings -> Developer settings
#                                        -> Personal access tokens -> Delete
#                                        dann neu erzeugen + gitcreds::gitcreds_set()
#  "fatal: not a git repository"      -> Terminal im falschen Ordner:
#                                        cd ~/RProjects/master-dashboard
#  Allgemeiner Git-/GitHub-Check      -> usethis::git_sitrep()


# =============================================================================
#  C) EINMALIG (alles erledigt ✓ – nur zum Nachschlagen / neuer Rechner)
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
