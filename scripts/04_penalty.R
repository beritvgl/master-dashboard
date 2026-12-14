# =============================================================================
#  04_penalty.R – sqrt(MISE) in Abhängigkeit von der Penalisierung je Methode
#  -> schreibt app/data/penalty.rds (Tab "Penalisierung" in der App)
# =============================================================================
#  Methoden mit Strafe:
#    ERF           Formstrafe lambda*(xi - xi_global)^2 (Paper Gl. 3.10)        Gitter: 0 ... 100
#    GARCH-EVT-L1  Lasso-Strafe, lambda / lambda_max (log-Skala), + lambda.min / lambda.1se
#    EGAM          Strafe auf den xi-Smooth: konstant (∞) | "ts" (REML, schrumpfbar) | "tp" (REML, Gerade unbestraft)
#  Referenzen ohne Strafe: GPD, GARCH-EVT, EXQAR (waagerechte Linien).
#  Fehlermaß: sqrt(mean(rmse^2)) über Wiederholungen, rmse = RMSE des log-Quantils gegen den Oracle-VaR
#             (Analogon zu sqrt(MISE) im ERF-Paper, dort auf der Originalskala).
#
#  Start (Terminal, im Projektordner):
#    PEN_REP=30 CORES=3 caffeinate -i Rscript scripts/04_penalty.R 2>&1 | tee scripts/pen_log.txt
#  Schnelltest:  PEN_REP=2 CORES=1 Rscript scripts/04_penalty.R
# =============================================================================
Sys.setenv(NO_MAIN = "1")
source("scripts/03_simulation.R")                       # lädt Funktionen + CFG, rechnet nichts

PEN <- list(
  n_rep = as.integer(Sys.getenv("PEN_REP", "30")),
  cells = c("T1-A", "T1-C", "T2-lin-b", "T2-thr-b"),
  lam   = c(0, 0.001, 0.01, 0.1, 1, 10, 100),
  egam  = c("const", "ts", "tp")
)
spec_of <- function(id) CELLS[[which(vapply(CELLS, function(x) x$id, "") == id)[1]]]
EGAM_LAB <- c(const = "konstant (volle Strafe)", ts = "Smooth \"ts\" (REML, schrumpfbar)", tp = "Smooth \"tp\" (REML)")

pen_rep <- function(spec, r) {
  set.seed(CFG$seed + 7000L + 1000L * match(spec$id, vapply(CELLS, function(x) x$id, "")) + r)
  s <- simulate(spec); taus <- CFG$taus; nte <- CFG$n_te
  i_tr <- CFG$burn + seq_len(spec$n_tr); i_te <- CFG$burn + spec$n_tr + seq_len(nte)
  Fi <- feat_int(s$L); Fi_tr <- Fi[i_tr, ]; Fi_te <- Fi[i_te, ]; Ltr <- s$L[i_tr]
  t2 <- spec$exp == "T2"
  if (t2) { Fx_tr <- cbind(Fi_tr, s$X[i_tr, ]); Fx_te <- cbind(Fi_te, s$X[i_te, ]) }
  Qo <- oracle_q(s, i_te, taus); out <- list()
  ev <- function(Q, method, pen, pen_lab) {                 # Q: n_te x length(taus)
    do.call(rbind, lapply(seq_along(taus), function(j)
      data.frame(cell = spec$id, rep = r, method = method, pen = pen, pen_lab = pen_lab, tau = taus[j],
                 mse = mean((log(pmax(Q[, j], 1e-3)) - log(pmax(Qo[, j], 1e-3)))^2))))
  }
  add <- function(expr) tryCatch(expr, error = function(e) message("  ", spec$id, ": ", conditionMessage(e)))
  gs <- tryCatch(garch_stage(s$L, i_tr, i_te), error = function(e) NULL)
  # Referenzen
  add(out[["gpd"]]  <- ev(m_gpd(Ltr, nte, taus)$Q, "GPD", NA, "keine Strafe"))
  add(if (!is.null(gs)) out[["ge"]] <- ev(evt_from_z((Ltr - gs$mu_tr) / gs$sig_tr, gs$mu_te, gs$sig_te, taus)$Q, "GARCH-EVT", NA, "keine Strafe"))
  add(out[["exq"]] <- ev(m_exqar(Ltr, Fi_tr, Fi_te, taus)$Q, "EXQAR", NA, "keine Strafe"))
  # ERF: lambda-Gitter (eine Forest-Anpassung, viele Bin-Fits)
  add({ erf <- if (t2) m_erf(Ltr, Fx_tr, Fx_te, taus, lam = PEN$lam) else m_erf(Ltr, Fi_tr, Fi_te, taus, lam = PEN$lam)
  out[["erf"]] <- do.call(rbind, lapply(seq_along(PEN$lam), function(k) ev(erf$path[[k]], "ERF", PEN$lam[k], format(PEN$lam[k])))) })
  # L1: Lasso-Pfad (nur T2)
  if (t2 && !is.null(gs)) add({
    pth <- m_l1_path(gs, Ltr, s$X[i_tr, ], s$X[i_te, ], taus)
    out[["l1"]] <- do.call(rbind, lapply(seq_along(pth$ratio), function(k)
      cbind(ev(pth$Q[[k]], "GARCH-EVT-L1", log10(pth$ratio[k]), ifelse(pth$is_min[k], "lambda.min", ifelse(pth$is_1se[k], "lambda.1se", "Pfad"))))))
  })
  # EGAM: Strafvarianten für xi
  for (sh in PEN$egam) add({
    m <- if (t2) m_egam(Ltr, Fi_tr, Fi_te, taus, s$X[i_tr, ], s$X[i_te, ], shape = sh) else m_egam(Ltr, Fi_tr, Fi_te, taus, shape = sh)
    out[[paste0("eg_", sh)]] <- ev(m$Q, "EGAM", NA, EGAM_LAB[[sh]])
  })
  do.call(rbind, out)
}

t0 <- Sys.time(); RES <- list()
for (id in PEN$cells) {
  spec <- spec_of(id); message(sprintf("[%s] %s (%d Wiederholungen)", format(Sys.time(), "%H:%M"), id, PEN$n_rep))
  f <- function(r) pen_rep(spec, r)
  res <- if (CFG$cores > 1) parallel::mclapply(seq_len(PEN$n_rep), f, mc.cores = CFG$cores) else lapply(seq_len(PEN$n_rep), f)
  RES[[id]] <- do.call(rbind, Filter(is.data.frame, res))
}
R <- do.call(rbind, RES)
R$pen_key <- ifelse(is.na(R$pen) | R$pen_lab %in% c("lambda.min", "lambda.1se"), R$pen_lab, as.character(R$pen))
SUM <- do.call(rbind, lapply(split(R, list(R$cell, R$method, R$pen_key, R$tau), drop = TRUE), function(d) {
  n <- nrow(d); m <- mean(d$mse); se <- sd(d$mse) / sqrt(n)
  data.frame(cell = d$cell[1], method = d$method[1], pen = if (all(is.na(d$pen))) NA_real_ else mean(d$pen), pen_lab = d$pen_lab[1], tau = d$tau[1], n = n,
             rmse = sqrt(m), lo = sqrt(max(m - 1.96 * se, 0)), hi = sqrt(m + 1.96 * se))
}))
rownames(SUM) <- NULL
dir.create("app/data", showWarnings = FALSE, recursive = TRUE)
saveRDS(list(summ = SUM, cfg = c(PEN, list(taus = CFG$taus, created = Sys.Date(), erf_default = CFG$erf_lambda))), "app/data/penalty.rds", compress = "xz")
message("✓ app/data/penalty.rds geschrieben (", round(difftime(Sys.time(), t0, units = "mins"), 1), " min)")
