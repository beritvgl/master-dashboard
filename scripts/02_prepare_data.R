# =============================================================================
#  02_prepare_data.R – Indexdaten laden + GARCH-Residuen -> app/data/indices.rds
# =============================================================================
#  Läuft LOKAL (nicht in der App): braucht quantmod + rugarch.
#  Aufruf im Projekt master-dashboard:  source("scripts/02_prepare_data.R")
#  Danach: App testen (shiny::runApp("app")) und publishen.
# =============================================================================

library(quantmod)
library(rugarch)
library(dplyr)

FROM <- "1997-01-01"
TO   <- "2026-11-30"

META <- tibble::tribble(
  ~ticker,  ~index,       ~country,            ~group,
  "^GSPC",  "S&P 500",    "USA",               "Developed",
  "^N225",  "Nikkei 225", "Japan",             "Developed",
  "^GDAXI", "DAX",        "Germany",           "Developed",
  "^FTSE",  "FTSE 100",   "UK",                "Developed",
  "^KS11",  "KOSPI",      "South Korea",       "Emerging",
  "^BSESN", "Sensex",     "India",             "Emerging",
  "^BVSP",  "Bovespa",    "Brazil",            "Emerging",
  "^HSI",   "Hang Seng",  "Hong Kong (China)", "Emerging"
)

# AR(1)-GJR-GARCH(1,1) mit t-Innovationen (Filter wie bei GARCH-EVT)
SPEC <- ugarchspec(
  variance.model     = list(model = "gjrGARCH", garchOrder = c(1, 1)),
  mean.model         = list(armaOrder = c(1, 0), include.mean = TRUE),
  distribution.model = "std"
)

load_one <- function(tk, name) {
  message("Lade ", name, " (", tk, ") …")
  x <- getSymbols(tk, src = "yahoo", from = FROM, to = TO, auto.assign = FALSE)
  p <- na.omit(Ad(x))
  p <- p[as.numeric(p) > 0]

  d <- data.frame(date = as.Date(index(p)), price = as.numeric(p))
  d$ret <- c(NA, 100 * diff(log(d$price)))          # Log-Rendite in %
  d <- d[-1, ]

  fit <- ugarchfit(SPEC, data = d$ret, solver = "hybrid")
  d$resid <- as.numeric(residuals(fit, standardize = TRUE))  # z_t (in-sample, volle Historie)

  d$index  <- name
  d$ticker <- tk
  d
}

DATA <- bind_rows(Map(load_one, META$ticker, META$index))

dir.create("app/data", showWarnings = FALSE, recursive = TRUE)
saveRDS(
  list(
    meta    = META,
    data    = DATA[, c("index", "ticker", "date", "price", "ret", "resid")],
    info    = list(source = "Yahoo Finance (quantmod), adjusted close",
                   garch  = "AR(1)-GJR-GARCH(1,1), Student-t, fitted on full sample",
                   created = Sys.Date())
  ),
  "app/data/indices.rds", compress = "xz"
)

message("✓ app/data/indices.rds geschrieben: ",
        nrow(DATA), " Zeilen, ", length(unique(DATA$index)), " Indizes")
