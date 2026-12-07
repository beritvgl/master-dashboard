# =============================================================================
#  packages.R – alle Pakete für master-dashboard (App + Algorithmen)
# =============================================================================
#  Aufruf:  source("scripts/packages.R")
#  Installiert nur, was FEHLT. Kann beliebig oft ausgeführt werden.
#  Danach automatisch: renv::snapshot()
# =============================================================================

options(install.packages.compile.from.source = "never")   # Binärpakete bevorzugen

# -----------------------------------------------------------------------------
# Paketlisten
# -----------------------------------------------------------------------------
pkgs_app <- c(               # Anzeige / Publishen (alle webR-fähig außer usethis/httpuv)
  "shiny", "shinylive", "httpuv", "usethis",
  "bslib", "markdown",
  "dplyr", "tidyr", "ggplot2", "patchwork"
)

pkgs_data <- c(              # Datenabruf
  "quantmod", "xts", "readxl"
)

pkgs_methods <- c(           # Algorithmen (CRAN)
  "rugarch",                 # GARCH-EVT, Verteilungen (rdist/qdist) für die Simulation
  "evd",                     # GPD
  "quantreg",                # Quantilregression (EXQAR)
  "grf",                     # Quantile Forest (Zwischenquantile, Basis für ERF)
  "glmnet",                  # GARCH-EVT-L1 (Lasso)
  "evgam",                   # EGAM (GPD mit GAM für Skala und Form)
  "sandwich",                # Newey-West für Diebold-Mariano
  "torch", "EQRN",           # EQRN (Neuronales Netz)
  "remotes"                  # für GitHub-Installationen
)

pkgs_github <- c(            # Algorithmen (nur GitHub) – werden kompiliert
  erf  = "nicolagnecco/erf",
  gbex = "JVelthoen/gbex"
)

# -----------------------------------------------------------------------------
# 1) CRAN-Pakete: nur fehlende installieren
# -----------------------------------------------------------------------------
cran   <- c(pkgs_app, pkgs_data, pkgs_methods)
fehlt  <- cran[!vapply(cran, requireNamespace, logical(1), quietly = TRUE)]

if (length(fehlt)) {
  message("Installiere (CRAN): ", paste(fehlt, collapse = ", "))
  install.packages(fehlt, type = "binary")   # nur nötige Abhängigkeiten, keine "Suggests"
} else {
  message("CRAN-Pakete: alles vorhanden")
}

# -----------------------------------------------------------------------------
# 2) GitHub-Pakete: nur fehlende installieren
#    Falls Kompilieren scheitert -> ~/.R/Makevars prüfen (siehe 00_Anleitung, Abschnitt 9)
# -----------------------------------------------------------------------------
for (p in names(pkgs_github)) {
  if (!requireNamespace(p, quietly = TRUE)) {
    message("Installiere (GitHub): ", pkgs_github[[p]])
    remotes::install_github(pkgs_github[[p]], upgrade = "never")
  }
}

# EQRN ggf. von GitHub, falls nicht auf CRAN verfügbar
if (!requireNamespace("EQRN", quietly = TRUE)) {
  message("EQRN nicht auf CRAN -> GitHub")
  remotes::install_github("opasche/EQRN", upgrade = "never")
}

# -----------------------------------------------------------------------------
# 3) Torch-Backend (libtorch) für EQRN – nur bei Bedarf, lädt ca. 1 GB
# -----------------------------------------------------------------------------
INSTALL_TORCH <- FALSE   # auf TRUE setzen, wenn EQRN hier laufen soll
if (INSTALL_TORCH) {
  tryCatch(torch::install_torch(),
           error = function(e) message("Torch-Backend: ", conditionMessage(e)))
}

# -----------------------------------------------------------------------------
# 4) Check + Paketstand einfrieren
# -----------------------------------------------------------------------------
alle  <- c(cran, names(pkgs_github))
check <- data.frame(paket = alle,
                    ok    = vapply(alle, requireNamespace, logical(1), quietly = TRUE),
                    row.names = NULL)
print(check[!check$ok, , drop = FALSE])
if (all(check$ok)) message("✓ Alle Pakete installiert")

if (requireNamespace("renv", quietly = TRUE)) renv::snapshot(prompt = FALSE)
