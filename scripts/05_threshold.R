# =============================================================================
#  05_threshold.R – sqrt(MISE) in Abhängigkeit von der Schwelle tau0 (Schritt 3.5)
#  -> schreibt app/data/threshold.rds
#  Je Methode wird die Schwelle (GPD/GARCH-EVT: Quantil der Verluste bzw. der standardisierten Residuen;
#  EXQAR/ERF/EGAM: Quantil tau0 der QR bzw. des Forests) variiert. Alles andere bleibt wie im Hauptlauf.
#  Fehlermaß: sqrt(mean(rmse^2)) über Wiederholungen, rmse = RMSE des log-Quantils gegen den Oracle-VaR.
#
#  Start (Terminal, im Projektordner):
#    THR_REP=30 CORES=3 caffeinate -i Rscript scripts/05_threshold.R 2>&1 | tee scripts/thr_log.txt
#  Schnelltest:  THR_REP=2 CORES=1 Rscript scripts/05_threshold.R
# =============================================================================
Sys.setenv(NO_MAIN = "1")
source("scripts/03_simulation.R")

THR <- list(
  n_rep = as.integer(Sys.getenv("THR_REP", "30")),
  cells = c("T1-A", "T1-C", "T2-lin-b", "T2-thr-b"),
  tau0  = c(0.7, 0.8, 0.9, 0.95)
)
spec_of <- function(id) CELLS[[which(vapply(CELLS, function(x) x$id, "") == id)[1]]]

thr_rep <- function(spec, r) {
  set.seed(CFG$seed + 9000L + 1000L * match(spec$id, vapply(CELLS, function(x) x$id, "")) + r)
  s <- simulate(spec); taus <- CFG$taus; nte <- CFG$n_te
  i_tr <- CFG$burn + seq_len(spec$n_tr); i_te <- CFG$burn + spec$n_tr + seq_len(nte)
  Fi <- feat_int(s$L); Fi_tr <- Fi[i_tr, ]; Fi_te <- Fi[i_te, ]; Ltr <- s$L[i_tr]
  t2 <- spec$exp == "T2"
  if (t2) { Fx_tr <- cbind(Fi_tr, s$X[i_tr, ]); Fx_te <- cbind(Fi_te, s$X[i_te, ]) }
  Qo <- oracle_q(s, i_te, taus); out <- list()
  ev <- function(Q, method, t0) do.call(rbind, lapply(seq_along(taus), function(j)
    data.frame(cell = spec$id, rep = r, method = method, tau0 = t0, tau = taus[j],
               mse = mean((log(pmax(Q[, j], 1e-3)) - log(pmax(Qo[, j], 1e-3)))^2))))
  add <- function(key, expr) tryCatch({ out[[key]] <<- expr }, error = function(e) message("  ", spec$id, " ", key, ": ", conditionMessage(e)))
  gs <- tryCatch(garch_stage(s$L, i_tr, i_te), error = function(e) NULL)
  for (t0 in THR$tau0) {
    k <- function(m) paste0(m, "_", t0)
    add(k("gpd"), ev(m_gpd(Ltr, nte, taus, tau0 = t0)$Q, "GPD", t0))
    if (!is.null(gs)) add(k("ge"), ev(evt_from_z((Ltr - gs$mu_tr) / gs$sig_tr, gs$mu_te, gs$sig_te, taus, tau0 = t0)$Q, "GARCH-EVT", t0))
    if (t2 && !is.null(gs)) add(k("l1"), ev(m_garch_l1(gs, Ltr, s$X[i_tr, ], s$X[i_te, ], taus, tau0 = t0)$Q, "GARCH-EVT-L1", t0))
    add(k("exq"), ev(m_exqar(Ltr, Fi_tr, Fi_te, taus, tau0 = t0)$Q, "EXQAR", t0))
    add(k("erf"), ev(if (t2) m_erf(Ltr, Fx_tr, Fx_te, taus, tau0 = t0)$Q else m_erf(Ltr, Fi_tr, Fi_te, taus, tau0 = t0)$Q, "ERF", t0))
    add(k("eg"),  ev(if (t2) m_egam(Ltr, Fi_tr, Fi_te, taus, s$X[i_tr, ], s$X[i_te, ], tau0 = t0)$Q else m_egam(Ltr, Fi_tr, Fi_te, taus, tau0 = t0)$Q, "EGAM", t0))
  }
  do.call(rbind, out)
}

t0 <- Sys.time(); RES <- list()
for (id in THR$cells) {
  spec <- spec_of(id); message(sprintf("[%s] %s (%d Wiederholungen)", format(Sys.time(), "%H:%M"), id, THR$n_rep))
  f <- function(r) thr_rep(spec, r)
  res <- if (CFG$cores > 1) parallel::mclapply(seq_len(THR$n_rep), f, mc.cores = CFG$cores) else lapply(seq_len(THR$n_rep), f)
  RES[[id]] <- do.call(rbind, Filter(is.data.frame, res))
}
R <- do.call(rbind, RES)
SUM <- do.call(rbind, lapply(split(R, list(R$cell, R$method, R$tau0, R$tau), drop = TRUE), function(d) {
  n <- nrow(d); m <- mean(d$mse); se <- sd(d$mse) / sqrt(n)
  data.frame(cell = d$cell[1], method = d$method[1], tau0 = d$tau0[1], tau = d$tau[1], n = n,
             rmse = sqrt(m), lo = sqrt(max(m - 1.96 * se, 0)), hi = sqrt(m + 1.96 * se))
}))
rownames(SUM) <- NULL
dir.create("app/data", showWarnings = FALSE, recursive = TRUE)
saveRDS(list(summ = SUM, cfg = c(THR, list(taus = CFG$taus, created = Sys.Date()))), "app/data/threshold.rds", compress = "xz")
message("✓ app/data/threshold.rds geschrieben (", round(difftime(Sys.time(), t0, units = "mins"), 1), " min)")
