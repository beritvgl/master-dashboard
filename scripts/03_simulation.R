# =============================================================================
#  03_simulation.R – Simulationsexperiment T1 (intern) + T2 (extern)
#  -> schreibt app/data/simulation.rds (wird vom Tab "Simulation" gelesen)
# =============================================================================
#  Läuft LOKAL (rechenintensiv, nicht in Shinylive).
#  Schnelltest:  Sys.setenv(N_REP = 3);   source("scripts/03_simulation.R")
#  Final:        Sys.setenv(N_REP = 100, CORES = 4); source("scripts/03_simulation.R")
#  Optional:     Sys.setenv(USE_EQRN = 1)   (braucht EQRN + torch)
#  Noch NICHT enthalten: GBEX. Ungetestet: EGAM, EQRN und Teile des Rests, bitte mit N_REP = 3 starten.
# =============================================================================

suppressPackageStartupMessages({
  library(rugarch); library(grf); library(quantreg); library(glmnet); library(rpart)
})

CFG <- list(
  n_rep = as.integer(Sys.getenv("N_REP", "5")),
  cores = as.integer(Sys.getenv("CORES", "1")),
  n_te  = 1000L, burn = 500L,
  taus  = c(0.95, 0.99, 0.995), tau_line = 2L,     # tau_line = Index von 0.99
  tau0 = as.numeric(Sys.getenv("TAU0", "0.8")),     # gemeinsames Zwischenquantil / Schwelle ALLER Methoden (Paper: 0,8); Sensitivität: 05_threshold.R
  tau_plot = NA_real_,                              # Niveau, auf dem GPD-Skala und Oracle-xi/-sigma gezeigt werden (= tau0, siehe unten)
  use_eqrn = Sys.getenv("USE_EQRN", "0") == "1",
  erf_lambda = as.numeric(Sys.getenv("ERF_LAMBDA", "1")),   # ERF-Formstrafe lam*(xi - xi_global)^2, ERF-Paper Gl. (3.10); 0 = ungestraft
  n_boot = 1000L, n_long = 200000L, seed = 2026L, ref = "GARCH-EVT", refs = c("GPD", "GARCH-EVT")
)
CFG$tau_plot <- CFG$tau0
if (.Platform$OS.type == "windows") CFG$cores <- 1L

# ---- DGP-Parameter (kalibriert an S&P 500, siehe Design) -----------------------
P <- list(
  A  = list(mu = -0.03, phi = -0.09, omega = 0.0294, alpha = 0.09, gamma = 0, beta = 0.89,
            dist = "std", nu = 3.5, skew = 1),            # nu 4 -> 3.5: GPD-xi war 0.28, Ziel 0.34-0.38
  B  = list(mu = -0.03, phi = -0.09, omega = 1.4679 * 0.02, alpha = 0.02, gamma = 0.10, beta = NA,
            dist = "sstd", nu = 4, skew = 1.1),           # skew 1.1: ANNAHME; beta wird unten so gesetzt, dass Persistenz = 0.98
  C  = list(sig = c(0.8, 2.37), nu = c(6, 3.0), mu = c(-0.06, 0.10), p11 = 0.997, p22 = 0.985),
  T2 = list(mu = -0.03, phi = -0.09, omega_h = 0.0734, alpha_h = 0.05, beta_h = 0.90, nu = 4,
            rho = c(0.95, 0.90, 0.98, 0.90, 0.80, 0.30), k_noise = 10)
)

# GJR-Persistenz bei schiefer t: alpha + gamma * E[z^2 1{z>0}] + beta = 0.98 (sonst quasi-integriert, Varianz explodiert)
local({
  set.seed(1); z <- rugarch::rdist(P$B$dist, 1e6, shape = P$B$nu, skew = P$B$skew)
  s_pos <- mean(z^2 * (z > 0))
  P$B$beta <<- 0.98 - P$B$alpha - P$B$gamma * s_pos
  message(sprintf("DGP B: E[z^2 1(z>0)] = %.3f -> beta = %.3f", s_pos, P$B$beta))
})

CELLS <- c(
  lapply(c("A", "B", "C"), function(d) list(id = paste0("T1-", d), exp = "T1", dgp = d, n_tr = 2000L)),
  list(list(id = "T1-A-5000", exp = "T1", dgp = "A", n_tr = 5000L)),
  unlist(lapply(c("lin", "thr"), function(g)
    lapply(c("a", "b", "c"), function(cs)
      list(id = paste0("T2-", g, "-", cs), exp = "T2", g = g, case = cs, n_tr = 2000L))),
    recursive = FALSE)
)

# ---- Verteilungs-Helfer (rugarch: standardisiert, Varianz 1) -------------------
rz <- function(p, n) rugarch::rdist(p$dist, n, shape = p$nu, skew = p$skew)
qz <- function(p, tau) rugarch::qdist(p$dist, tau, shape = p$nu, skew = p$skew)
dz <- function(p, x) rugarch::ddist(p$dist, x, shape = p$nu, skew = p$skew)

# ---- DGPs --------------------------------------------------------------------
sim_garch <- function(n, p) {                       # A: gamma = 0, B: GJR (Indikator auf Verlustschock e > 0)
  z <- rz(p, n); h <- m <- L <- numeric(n)
  h[1] <- p$omega / (1 - p$alpha - p$gamma / 2 - p$beta); m[1] <- p$mu; L[1] <- m[1] + sqrt(h[1]) * z[1]
  for (t in 2:n) {
    e <- L[t - 1] - m[t - 1]
    m[t] <- p$mu + p$phi * L[t - 1]
    h[t] <- p$omega + (p$alpha + p$gamma * (e > 0)) * e^2 + p$beta * h[t - 1]
    L[t] <- m[t] + sqrt(h[t]) * z[t]
  }
  list(type = "garch", L = L, m = m, sig = sqrt(h), zp = p, X = NULL)
}

sim_regime <- function(n, p) {                      # C: 2-Zustands-Markov, t-Innovationen je Zustand
  s <- integer(n); s[1] <- 1L + (runif(1) < (1 - p$p11) / ((1 - p$p11) + (1 - p$p22)))
  for (t in 2:n) s[t] <- if (s[t - 1] == 1L) ifelse(runif(1) < p$p11, 1L, 2L) else ifelse(runif(1) < p$p22, 2L, 1L)
  z <- numeric(n)
  for (k in 1:2) z[s == k] <- rugarch::rdist("std", sum(s == k), shape = p$nu[k])
  L <- p$mu[s] + p$sig[s] * z
  f1 <- rugarch::ddist("std", (L - p$mu[1]) / p$sig[1], shape = p$nu[1]) / p$sig[1]
  f2 <- rugarch::ddist("std", (L - p$mu[2]) / p$sig[2], shape = p$nu[2]) / p$sig[2]
  pi2 <- numeric(n); pi2[1] <- (1 - p$p11) / ((1 - p$p11) + (1 - p$p22))       # P(S_t = 2 | L_1..L_{t-1})
  for (t in 1:(n - 1)) {
    post <- pi2[t] * f2[t] / (pi2[t] * f2[t] + (1 - pi2[t]) * f1[t])
    pi2[t + 1] <- post * p$p22 + (1 - post) * (1 - p$p11)
  }
  list(type = "regime", L = L, pi2 = pi2, p = p, X = NULL)
}

q_regime <- function(s, idx, taus) {                # wahres Quantil der Mischverteilung (Hamilton-Filter)
  p <- s$p; out <- matrix(NA_real_, length(idx), length(taus))
  for (i in seq_along(idx)) for (j in seq_along(taus)) {
    pi <- s$pi2[idx[i]]
    F <- function(x) (1 - pi) * rugarch::pdist("std", (x - p$mu[1]) / p$sig[1], shape = p$nu[1]) +
      pi * rugarch::pdist("std", (x - p$mu[2]) / p$sig[2], shape = p$nu[2]) - taus[j]
    out[i, j] <- uniroot(F, c(-5, 60), tol = 1e-6)$root
  }
  out
}

make_R <- function(rc, k) { R <- matrix(rc, k, k); diag(R) <- 1; R }

sim_X <- function(n, p, change_at, rc_pre, rc_post) {   # latente AR(1)-Kovariaten, Innovationen equikorreliert
  k <- length(p$rho); Z <- matrix(rnorm(n * k), n, k); E <- Z
  if (is.null(change_at)) change_at <- n
  E[1:change_at, ] <- Z[1:change_at, , drop = FALSE] %*% chol(make_R(rc_pre, k))
  if (change_at < n) E[(change_at + 1):n, ] <- Z[(change_at + 1):n, , drop = FALSE] %*% chol(make_R(rc_post, k))
  X <- matrix(0, n, k); X[1, ] <- rnorm(k)
  for (t in 2:n) X[t, ] <- p$rho * X[t - 1, ] + sqrt(1 - p$rho^2) * E[t, ]
  cbind(X, matrix(rnorm(n * p$k_noise), n, p$k_noise))   # X7..X16: reines Rauschen
}

g_fun <- function(X, type) {
  if (type == "lin") 0.5 * X[, 1] + 0.25 * X[, 2] else 1.4 * (X[, 1] > 1) + 0.4 * pmax(X[, 2], 0)
}

c_const <- local({                                   # Normierung E[exp(g)] = 1 (numerisch)
  cache <- list()
  function(rc, gtype, p) {
    key <- paste(rc, gtype)
    if (is.null(cache[[key]])) {
      X <- sim_X(1e5, p, NULL, rc, rc)
      cache[[key]] <<- mean(exp(g_fun(X[-nrow(X), ], gtype)))
    }
    cache[[key]]
  }
})

sim_t2 <- function(n_tr, n_te, burn, p, gtype, case) {
  n  <- burn + n_tr + n_te
  rc <- switch(case, a = c(0, 0), b = c(0.5, 0.5), c = c(0.2, 0.8))   # c: Bruch am Trainingsende
  X  <- sim_X(n, p, burn + n_tr, rc[1], rc[2])
  Xl <- rbind(rep(0, ncol(X)), X[-n, ]); colnames(Xl) <- paste0("X", seq_len(ncol(X)))   # Zeile t = X_{t-1}
  gt <- g_fun(Xl, gtype)
  cs <- c(c_const(rc[1], gtype, p), c_const(rc[2], gtype, p))
  ct <- ifelse(seq_len(n) <= burn + n_tr, cs[1], cs[2])
  z  <- rugarch::rdist("std", n, shape = p$nu)
  h <- m <- L <- sig <- numeric(n)
  h[1] <- p$omega_h / (1 - p$alpha_h - p$beta_h); m[1] <- p$mu
  sig[1] <- sqrt(h[1] * exp(gt[1]) / ct[1]); L[1] <- m[1] + sig[1] * z[1]
  for (t in 2:n) {
    h[t]   <- p$omega_h + (p$alpha_h * z[t - 1]^2 + p$beta_h) * h[t - 1]
    sig[t] <- sqrt(h[t] * exp(gt[t]) / ct[t])
    m[t]   <- p$mu + p$phi * L[t - 1]
    L[t]   <- m[t] + sig[t] * z[t]
  }
  list(type = "garch", L = L, m = m, sig = sig, zp = list(dist = "std", nu = p$nu, skew = 1),
       X = Xl, gsd = sd(gt[-seq_len(burn)] / 2))
}

simulate <- function(spec) {
  n <- CFG$burn + spec$n_tr + CFG$n_te
  if (spec$exp == "T1") switch(spec$dgp, A = sim_garch(n, P$A), B = sim_garch(n, P$B), C = sim_regime(n, P$C))
  else sim_t2(spec$n_tr, CFG$n_te, CFG$burn, P$T2, spec$g, spec$case)
}

oracle_q <- function(s, idx, taus) {
  if (s$type == "regime") return(q_regime(s, idx, taus))
  s$m[idx] + outer(s$sig[idx], qz(s$zp, taus))
}

oracle_tail_regime <- function(s, idx) {              # NÄHERUNG: lokale GPD der Mischverteilung beim bedingten tau0-Quantil (0,8)
  p <- s$p; pi <- s$pi2[idx]; u <- q_regime(s, idx, CFG$tau_plot)[, 1]
  dens <- function(x) (1 - pi) * rugarch::ddist("std", (x - p$mu[1]) / p$sig[1], shape = p$nu[1]) / p$sig[1] +
    pi * rugarch::ddist("std", (x - p$mu[2]) / p$sig[2], shape = p$nu[2]) / p$sig[2]
  surv <- function(x) 1 - ((1 - pi) * rugarch::pdist("std", (x - p$mu[1]) / p$sig[1], shape = p$nu[1]) +
                             pi * rugarch::pdist("std", (x - p$mu[2]) / p$sig[2], shape = p$nu[2]))
  h <- function(x) surv(x) / dens(x)                 # inverse Hazard-Rate: lokale GPD-Skala; ihre Steigung = lokales xi
  d <- 0.05 * u
  list(xi = (h(u + d) - h(u - d)) / (2 * d), sc = h(u))
}

pseudo_gpd <- local({                                # (xi, beta) der GPD, die ein ML-Fit an die WAHREN Exceedances über dem tau0-Quantil (0,8) trifft
  cache <- list()                                     # (pre-asymptotisch: für t4 ca. 0,16 statt 1/nu = 0,25)
  function(zp) {
    key <- paste(zp$dist, zp$nu, zp$skew)
    if (is.null(cache[[key]])) {
      old <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv()) else NULL
      set.seed(99); z <- rz(zp, 1e6)
      if (!is.null(old)) assign(".Random.seed", old, globalenv())
      u <- unname(quantile(z, CFG$tau_plot)); f <- gpd_fit(z[z > u] - u)
      cache[[key]] <<- c(xi = f[["xi"]], beta = f[["sigma"]])
    }
    cache[[key]]
  }
})

oracle_tail <- function(s, idx) {                    # wahre GPD-Näherung über dem bedingten tau0-Quantil (0,8)
  if (s$type == "regime") return(oracle_tail_regime(s, idx))
  pg <- pseudo_gpd(s$zp)
  list(xi = rep(pg[["xi"]], length(idx)), sc = s$sig[idx] * pg[["beta"]])
}

# ---- Kovariaten ----------------------------------------------------------------
feat_int <- function(L, lam = 0.94) {                # F_int: alles mit Verzögerung >= 1
  n <- length(L); lagk <- function(x, k) c(rep(NA_real_, k), x[seq_len(n - k)])
  rv <- sqrt(as.numeric(stats::filter(L^2, rep(1 / 22, 22), sides = 1)))
  s2 <- numeric(n); s2[1] <- L[1]^2
  for (t in 2:n) s2[t] <- lam * s2[t - 1] + (1 - lam) * L[t - 1]^2
  cbind(I1 = lagk(L, 1), I2 = abs(lagk(L, 1)), I3 = lagk(rv, 1),
        I4 = lagk(L, 2), I5 = lagk(L, 3), I6 = lagk(L, 4), I7 = lagk(L, 5), I8 = sqrt(s2))
}

# ---- GPD-Bausteine -------------------------------------------------------------
gpd_fit <- function(y) {                             # ML, xi in (-0.2, 1.0)
  nll <- function(par) {
    xi <- -0.2 + 1.2 * plogis(par[1]); sg <- exp(par[2]); z <- 1 + xi * y / sg
    if (any(z <= 0)) return(1e10)
    length(y) * log(sg) + (1 / xi + 1) * sum(log(z))
  }
  o <- optim(c(0, log(mean(y))), nll, method = "Nelder-Mead")
  c(xi = -0.2 + 1.2 * plogis(o$par[1]), sigma = exp(o$par[2]))
}
tail_q <- function(tau, tau0, q0, xi, sg) { xi <- pmax(xi, 0.01); q0 + sg / xi * (((1 - tau) / (1 - tau0))^(-xi) - 1) }
sc_at  <- function(sg0, xi, tau0, tau1 = CFG$tau_plot) sg0 * ((1 - tau1) / (1 - tau0))^(-pmax(xi, 0.01))

# ---- Methoden (jeweils: Q = n_te x length(taus), xi, sc = GPD-Skala bei tau_plot) ---
m_gpd <- function(Ltr, nte, taus, tau0 = CFG$tau0) {
  u <- unname(quantile(Ltr, tau0)); f <- gpd_fit(Ltr[Ltr > u] - u)
  q <- sapply(taus, function(t) tail_q(t, tau0, u, f[["xi"]], f[["sigma"]]))
  list(Q = matrix(rep(q, each = nte), nte, length(taus)), xi = rep(f[["xi"]], nte),
       sc = rep(sc_at(f[["sigma"]], f[["xi"]], tau0), nte))
}

garch_stage <- function(L, i_tr, i_te) {             # AR(1)-GARCH(1,1), QML (norm), Parameter fix aus Training
  spec <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                     mean.model = list(armaOrder = c(1, 0), include.mean = TRUE), distribution.model = "norm")
  fit <- ugarchfit(spec, L[i_tr], solver = "hybrid")
  sp2 <- spec; setfixed(sp2) <- as.list(coef(fit))
  flt <- ugarchfilter(sp2, L[c(i_tr, i_te)])
  mu <- as.numeric(fitted(flt)); sg <- as.numeric(sigma(flt)); n1 <- length(i_tr)
  list(mu_tr = mu[1:n1], sig_tr = sg[1:n1], mu_te = mu[-(1:n1)], sig_te = sg[-(1:n1)], cf = coef(fit))
}

evt_from_z <- function(z_tr, mu_te, sig_te, taus, tau0 = CFG$tau0) {
  u <- unname(quantile(z_tr, tau0)); f <- gpd_fit(z_tr[z_tr > u] - u)
  zq <- sapply(taus, function(t) tail_q(t, tau0, u, f[["xi"]], f[["sigma"]]))
  list(Q = mu_te + outer(sig_te, zq), xi = rep(f[["xi"]], length(mu_te)),
       sc = sig_te * sc_at(f[["sigma"]], f[["xi"]], tau0))
}

m_garch_l1 <- function(gs, Ltr, Xtr, Xte, taus, tau0 = CFG$tau0) {    # zweistufig: Poisson-Lasso (log-Link) auf (eps/sigma)^2
  y  <- ((Ltr - gs$mu_tr) / gs$sig_tr)^2
  cv <- suppressWarnings(cv.glmnet(Xtr, y, family = "poisson", alpha = 1))
  g_tr <- as.numeric(predict(cv, Xtr, s = "lambda.min", type = "link"))
  g_te <- as.numeric(predict(cv, Xte, s = "lambda.min", type = "link"))
  c0 <- log(mean(exp(g_tr)))
  sig_tr <- gs$sig_tr * exp((g_tr - c0) / 2); sig_te <- gs$sig_te * exp((g_te - c0) / 2)
  r <- evt_from_z((Ltr - gs$mu_tr) / sig_tr, gs$mu_te, sig_te, taus, tau0)
  r$beta <- as.numeric(coef(cv, s = "lambda.min"))[-1]; r$sel <- r$beta != 0
  r
}

m_l1_path <- function(gs, Ltr, Xtr, Xte, taus, ratios = 10^seq(0, -4, length.out = 13)) {   # Lasso-Pfad: Q je lambda/lambda_max
  y  <- ((Ltr - gs$mu_tr) / gs$sig_tr)^2
  cv <- suppressWarnings(cv.glmnet(Xtr, y, family = "poisson", alpha = 1)); lmax <- max(cv$lambda)
  lams <- c(ratios * lmax, cv$lambda.min, cv$lambda.1se)
  Q <- lapply(lams, function(l) {
    g_tr <- as.numeric(predict(cv$glmnet.fit, Xtr, s = l, type = "link")); g_te <- as.numeric(predict(cv$glmnet.fit, Xte, s = l, type = "link"))
    c0 <- log(mean(exp(g_tr)))
    sig_tr <- gs$sig_tr * exp((g_tr - c0) / 2); sig_te <- gs$sig_te * exp((g_te - c0) / 2)
    evt_from_z((Ltr - gs$mu_tr) / sig_tr, gs$mu_te, sig_te, taus)$Q
  })
  list(ratio = lams / lmax, Q = Q, is_min = seq_along(lams) == length(lams) - 1, is_1se = seq_along(lams) == length(lams))
}

wgpd_fit <- function(y, w, start, xi0 = NA, lam = 0) {  # gewichtete GPD-ML (y > 0), xi in (-0.2, 1.0); Strafe lam*(xi - xi0)^2 wie ERF-Paper (3.10)
  keep <- w > 1e-6 * max(w); y <- y[keep]; w <- w[keep] / sum(w[keep])
  nll <- function(par) {
    xi <- -0.2 + 1.2 * plogis(par[1]); sg <- exp(par[2]); z <- 1 + xi * y / sg
    if (any(z <= 0)) return(1e10)
    -sum(w * (-log(sg) - (1 / xi + 1) * log(z))) + if (lam > 0) lam * (xi - xi0)^2 else 0
  }
  o <- optim(c(qlogis((start[["xi"]] + 0.2) / 1.2), log(start[["sigma"]])), nll, method = "Nelder-Mead")
  c(xi = -0.2 + 1.2 * plogis(o$par[1]), sigma = exp(o$par[2]))
}
# Extrapolation mit skalierten Exceedances: (L - q0) / q0 ~ GPD(sigma_n, xi); Q = q0 * (1 + sigma_n/xi * (r^-xi - 1))
scaled_q <- function(q0, sg, xi, tau, tau0) { xi <- pmax(xi, 0.01); q0 * (1 + sg / xi * (((1 - tau) / (1 - tau0))^(-xi) - 1)) }

m_exqar <- function(Ltr, Ftr, Fte, taus, tau0 = CFG$tau0) {   # lineare QR bei tau0 + globale GPD auf skalierten Exceedances
  d <- as.data.frame(Ftr); d$y <- Ltr
  fit <- suppressWarnings(quantreg::rq(y ~ ., data = d, tau = tau0))
  q0tr <- pmax(as.numeric(fitted(fit)), 0.05)
  q0te <- pmax(as.numeric(predict(fit, newdata = as.data.frame(Fte))), 0.05)
  e <- Ltr > q0tr; f <- gpd_fit((Ltr[e] - q0tr[e]) / q0tr[e])
  list(Q = sapply(taus, function(t) scaled_q(q0te, f[["sigma"]], f[["xi"]], t, tau0)),
       xi = rep(f[["xi"]], length(q0te)), sc = q0te * sc_at(f[["sigma"]], f[["xi"]], tau0),
       pred = function(F, tau) scaled_q(pmax(as.numeric(predict(fit, newdata = as.data.frame(F))), 0.05),
                                        f[["sigma"]], f[["xi"]], tau, tau0))
}

m_erf <- function(Ltr, Ftr, Fte, taus, tau0 = CFG$tau0, n_bins = 40, lam = CFG$erf_lambda) {
  # ERF-Variante: GRF-Quantil bei tau0; GPD (xi, sigma_n) auf skalierten Exceedances, lokal gewichtet mit GRF-Gewichten.
  # Aus Rechenzeitgründen je Bin von q0te (n_bins Stück) EIN gewichteter ML-Fit. Formstrafe lam*(xi - xi_global)^2 wie im Paper (3.10);
  # lam fest (CFG$erf_lambda) statt per Kreuzvalidierung (Paper, Anhang C). Skala: Mittel der neg. Log-Likelihood je Exceedance.
  # lam darf ein Vektor sein: Wald und Bins werden nur einmal gerechnet, Ergebnis für lam[1] + $path (Q je lam).
  qf <- grf::quantile_forest(Ftr, Ltr, quantiles = tau0, num.trees = 1000, min.node.size = 20)
  q0tr_raw <- as.numeric(predict(qf)$predictions)                                  # OOB
  q0te_raw <- as.numeric(predict(qf, Fte, quantiles = tau0)$predictions)
  q0tr <- pmax(q0tr_raw, 0.05); q0te <- pmax(q0te_raw, 0.05)
  ex <- which(Ltr > q0tr); wn <- (Ltr[ex] - q0tr[ex]) / q0tr[ex]
  fg <- gpd_fit(wn)
  W  <- grf::get_forest_weights(qf, Fte)
  br <- unique(quantile(q0te, seq(0, 1, length.out = n_bins + 1)))
  bin <- cut(q0te, br, include.lowest = TRUE, labels = FALSE); ub <- sort(unique(bin))
  wl <- lapply(ub, function(b) as.numeric(Matrix::colMeans(W[which(bin == b), , drop = FALSE]))[ex])
  fit_lam <- function(L) {
    pb <- t(sapply(seq_along(ub), function(i) {
      if (sum(wl[[i]]) < 1e-3) fg else tryCatch(wgpd_fit(wn, wl[[i]], fg, xi0 = fg[["xi"]], lam = L), error = function(e) fg)
    }))
    xi <- pb[match(bin, ub), 1]; sg <- pb[match(bin, ub), 2]
    list(xi = xi, sg = sg, Q = sapply(taus, function(t) scaled_q(q0te, sg, xi, t, tau0)))
  }
  r <- lapply(lam, fit_lam)
  list(Q = r[[1]]$Q,
       xi = r[[1]]$xi, sc = q0te * sc_at(r[[1]]$sg, r[[1]]$xi, tau0), q0tr = q0tr_raw, q0te = q0te_raw,
       path = if (length(lam) > 1) setNames(lapply(r, `[[`, "Q"), lam) else NULL,
       # pred (für Importance/Effekt): nur q0 variiert, (xi, sigma_n) global -> zeigt die Rolle der Features im Schwellenquantil
       pred = function(F, tau) scaled_q(pmax(as.numeric(predict(qf, F, quantiles = tau0)$predictions), 0.05),
                                        fg[["sigma"]], fg[["xi"]], tau, tau0))
}

m_egam <- function(Ltr, Ftr, Fte, taus, ext_tr = NULL, ext_te = NULL, tau0 = CFG$tau0, shape = Sys.getenv("EGAM_SHAPE", "ts")) {   # shape: "ts" | "tp" | "const"
  # EGAM (Youngman 2019), vereinfacht: Schwelle = lineare QR bei tau0 (Original: ALD-GAM), darüber GPD mit GAM:
  #   log sigma = s(I3) + I1 + I2 [+ X1..X16 linear in T2],   xi = s(I3, bs = "ts")   (nur Volatilität darf ξ verändern;
  #   Glättungsparameter per REML wie im Paper, "ts" erlaubt zusätzlich Schrumpfung auf konstantes ξ)
  # evgam-API (predict -> Spalten scale/shape) nur teilweise verifiziert, bitte mit N_REP = 3 prüfen.
  d <- as.data.frame(Ftr); d$y <- Ltr
  qfit <- suppressWarnings(quantreg::rq(y ~ ., data = d, tau = tau0))
  q0tr <- as.numeric(fitted(qfit)); q0te <- as.numeric(predict(qfit, newdata = as.data.frame(Fte)))
  dtr <- as.data.frame(Ftr); dte <- as.data.frame(Fte); lin <- character()
  if (!is.null(ext_tr)) { dtr <- cbind(dtr, as.data.frame(ext_tr)); dte <- cbind(dte, as.data.frame(ext_te)); lin <- colnames(ext_tr) }
  dtr$excess <- Ltr - q0tr; dtr <- dtr[dtr$excess > 0, ]
  f_sc <- as.formula(paste("excess ~ s(I3, k = 5) + I1 + I2", if (length(lin)) paste("+", paste(lin, collapse = " + "))))
  f_sh <- switch(shape, ts = ~ s(I3, k = 4, bs = "ts"), tp = ~ s(I3, k = 4), const = ~ 1)
  m <- evgam::evgam(list(f_sc, f_sh), data = dtr, family = "gpd")   # "ts": REML darf den Formterm auf konstant schrumpfen
  pr <- predict(m, newdata = dte, type = "response")
  sg <- pr$scale; xi <- pmin(0.9, pmax(0.02, pr$shape))
  list(Q = sapply(taus, function(t) q0te + sg / xi * (((1 - t) / (1 - tau0))^(-xi) - 1)),
       xi = xi, sc = sc_at(sg, xi, tau0),
       pred = function(F, tau) {
         nd <- as.data.frame(F); q0 <- as.numeric(predict(qfit, newdata = nd))
         pr <- predict(m, newdata = nd, type = "response"); xx <- pmin(0.9, pmax(0.02, pr$shape))
         q0 + pr$scale / xx * (((1 - tau) / (1 - tau0))^(-xx) - 1)
       })
}

m_eqrn <- function(Ltr, Ftr, Fte, erf_obj, taus) {       # nach README-Beispiel (EQRN_fit / EQRN_predict), ungetestet
  fit <- EQRN::EQRN_fit(Ftr, Ltr, erf_obj$q0tr, interm_lvl = 0.8, shape_fixed = FALSE,
                        net_structure = c(5, 5), n_epochs = 100, seed = 1)
  Q <- as.matrix(EQRN::EQRN_predict(fit, Fte, taus, erf_obj$q0te))
  list(Q = Q, xi = rep(NA_real_, nrow(Fte)), sc = rep(NA_real_, nrow(Fte)))
}

# ---- Auswertung ----------------------------------------------------------------
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))
lr_uc <- function(hit, p) {
  N <- sum(hit); n <- length(hit); ph <- N / n
  -2 * (xlogy(n - N, 1 - p) + xlogy(N, p) - xlogy(n - N, 1 - ph) - xlogy(N, ph))
}
lr_ind <- function(hit) {
  h <- as.integer(hit); a <- h[-length(h)]; b <- h[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- n01 / max(n00 + n01, 1); p11 <- n11 / max(n10 + n11, 1); p <- (n01 + n11) / max(n00 + n01 + n10 + n11, 1)
  -2 * (xlogy(n00 + n10, 1 - p) + xlogy(n01 + n11, p) -
          xlogy(n00, 1 - p01) - xlogy(n01, p01) - xlogy(n10, 1 - p11) - xlogy(n11, p11))
}
pin <- function(y, q, tau) mean((tau - (y < q)) * (y - q))

eval_q <- function(q, qo, y, tau) {
  hit <- y > q; uc <- lr_uc(hit, 1 - tau)
  c(rmse = sqrt(mean((log(pmax(q, 1e-3)) - log(pmax(qo, 1e-3)))^2)),
    qloss = pin(y, q, tau) / pin(y, qo, tau), viol = mean(hit),
    kup_p = pchisq(uc, 1, lower.tail = FALSE), cc_p = pchisq(uc + lr_ind(hit), 2, lower.tail = FALSE))
}

# ---- Eine Wiederholung in einer Zelle --------------------------------------------
tree_txt <- function(tr) {                           # lesbarer Baumtext: Bedingung, Tage, Ø VaR (geometrisch, Originalskala)
  fr <- tr$frame; id <- as.integer(rownames(fr)); lab <- labels(tr, digits = 3, minlength = 0)
  c("Knoten) Bedingung  [Tage, Ø VaR]      * = Endknoten",
    sprintf("%s%d) %s  [n=%d, Ø VaR %.2f]%s", strrep("  ", floor(log2(id))), id, ifelse(id == 1, "alle Tage", lab),
            fr$n, exp(fr$yval), ifelse(fr$var == "<leaf>", "  *", "")))
}

run_rep <- function(spec, rep_id, cell_no) {
  set.seed(CFG$seed + 1000L * cell_no + rep_id)
  s <- simulate(spec); taus <- CFG$taus; nte <- CFG$n_te; jl <- CFG$tau_line; tj <- taus[jl]
  i_tr <- CFG$burn + seq_len(spec$n_tr); i_te <- CFG$burn + spec$n_tr + seq_len(nte)
  Fi <- feat_int(s$L); Fi_tr <- Fi[i_tr, ]; Fi_te <- Fi[i_te, ]
  Ltr <- s$L[i_tr]; Lte <- s$L[i_te]
  M <- list()
  add <- function(nm, info, f, Fte = NULL) {
    r <- tryCatch(f(), error = function(e) { message("  ", spec$id, " ", nm, ": ", conditionMessage(e)); NULL })
    if (!is.null(r)) M[[nm]] <<- c(r, list(info = info, Fte = Fte))
  }
  add("GPD", "keine", function() m_gpd(Ltr, nte, taus))
  gs <- tryCatch(garch_stage(s$L, i_tr, i_te), error = function(e) NULL)
  if (!is.null(gs)) add("GARCH-EVT", "F_int", function() evt_from_z((Ltr - gs$mu_tr) / gs$sig_tr, gs$mu_te, gs$sig_te, taus))
  add("EXQAR", "F_int", function() m_exqar(Ltr, Fi_tr, Fi_te, taus), Fi_te)
  erf_i <- NULL; erf_x <- NULL
  add("ERF (F_int)", "F_int", function() { erf_i <<- m_erf(Ltr, Fi_tr, Fi_te, taus); erf_i }, Fi_te)
  add("EGAM (F_int)", "F_int", function() m_egam(Ltr, Fi_tr, Fi_te, taus), Fi_te)
  if (spec$exp == "T2") {
    Fe_tr <- s$X[i_tr, ]; Fe_te <- s$X[i_te, ]
    Fx_tr <- cbind(Fi_tr, Fe_tr); Fx_te <- cbind(Fi_te, Fe_te)
    if (!is.null(gs)) add("GARCH-EVT-L1", "F_int + F_ext", function() m_garch_l1(gs, Ltr, Fe_tr, Fe_te, taus))
    add("EGAM (F_int+F_ext)", "F_int + F_ext", function() m_egam(Ltr, Fi_tr, Fi_te, taus, Fe_tr, Fe_te), Fx_te)
    add("ERF (F_int+F_ext)", "F_int + F_ext", function() { erf_x <<- m_erf(Ltr, Fx_tr, Fx_te, taus); erf_x }, Fx_te)
    if (CFG$use_eqrn && !is.null(erf_x)) add("EQRN (F_int+F_ext)", "F_int + F_ext", function() m_eqrn(Ltr, Fx_tr, Fx_te, erf_x, taus))
  } else if (CFG$use_eqrn && !is.null(erf_i)) {
    add("EQRN (F_int)", "F_int", function() m_eqrn(Ltr, Fi_tr, Fi_te, erf_i, taus))
  }

  Qor <- oracle_q(s, i_te, taus)
  rows <- do.call(rbind, lapply(names(M), function(nm) do.call(rbind, lapply(seq_along(taus), function(j) {
    data.frame(cell = spec$id, rep = rep_id, method = nm, info = M[[nm]]$info, tau = taus[j],
               t(eval_q(M[[nm]]$Q[, j], Qor[, j], Lte, taus[j])))
  }))))

  # ---- Interpretierbarkeit ------------------------------------------------------
  lqo <- log(pmax(Qor[, jl], 1e-3)); lrm <- function(q) sqrt(mean((log(pmax(q, 1e-3)) - lqo)^2))
  imp <- NULL; pd <- NULL
  for (nm in names(M)) if (is.function(M[[nm]]$pred)) tryCatch({
    pr <- M[[nm]]$pred; Ft <- M[[nm]]$Fte; base <- lrm(pr(Ft, tj))
    imp <- rbind(imp, do.call(rbind, lapply(colnames(Ft), function(v) {          # Permutations-Importance (Anstieg des log-Quantil-RMSE)
      Fp <- Ft; Fp[, v] <- sample(Fp[, v])
      data.frame(cell = spec$id, rep = rep_id, method = nm, var = v, imp = lrm(pr(Fp, tj)) - base)
    })))
    if (spec$exp == "T2" && "X1" %in% colnames(Ft)) {                              # Effekt-Rekonstruktion X1 (partielle Abhängigkeit)
      xg <- seq(-2, 2, length.out = 17)
      lq <- sapply(xg, function(g) { Fp <- Ft; Fp[, "X1"] <- g; mean(log(pmax(pr(Fp, tj), 1e-3))) })
      pd <- rbind(pd, data.frame(cell = spec$id, rep = rep_id, method = nm, x = xg, est = lq - mean(lq)))
    }
  }, error = function(e) message("  ", spec$id, " Importance ", nm, ": ", conditionMessage(e)))
  if (spec$exp == "T2" && !is.null(M[["GARCH-EVT-L1"]])) {
    xg <- seq(-2, 2, length.out = 17); e <- M[["GARCH-EVT-L1"]]$beta[1] * xg / 2   # log sigma = g/2
    pd <- rbind(pd, data.frame(cell = spec$id, rep = rep_id, method = "GARCH-EVT-L1", x = xg, est = e - mean(e)))
  }
  if (!is.null(pd)) {                                                                 # Wahrheit: Effekt von X1 auf log sigma
    pd$truth <- if (spec$g == "lin") 0.25 * pd$x else 0.7 * (pd$x > 1)
    pd$truth <- pd$truth - ave(pd$truth, pd$cell, pd$method, pd$rep, FUN = mean)
  }
  gpar <- NULL
  if (!is.null(gs)) { cf <- gs$cf; nm <- names(cf)
  est <- c(mu = cf[["mu"]], ar1 = cf[["ar1"]], omega = cf[["omega"]], alpha1 = cf[["alpha1"]], beta1 = cf[["beta1"]])
  gpar <- data.frame(cell = spec$id, rep = rep_id, par = c(names(est), "persist"), est = c(est, est[["alpha1"]] + est[["beta1"]])) }

  line <- NULL; extra <- NULL
  if (rep_id == 1) {
    ot <- oracle_tail(s, i_te); tt <- seq_len(nte)
    f <- rbind(data.frame(t = tt, series = "Oracle", q = Qor[, jl], xi = ot$xi, sc = ot$sc),
               do.call(rbind, lapply(names(M), function(nm)
                 data.frame(t = tt, series = nm, q = M[[nm]]$Q[, jl], xi = M[[nm]]$xi, sc = M[[nm]]$sc))))
    line <- list(L = data.frame(t = tt, L = Lte), f = f)
    extra <- list()
    if (!is.null(M[["EGAM (F_int)"]]))                                                # geglätteter EGAM-Effekt von I3 auf xi / sigma
      extra$egam <- data.frame(cell = spec$id, I3 = Fi_te[, "I3"], xi = M[["EGAM (F_int)"]]$xi,
                               lsc = log(M[["EGAM (F_int)"]]$sc), xi_or = ot$xi)
    if (spec$exp == "T2") {                                                           # Kovariaten-Korrelation (Wahrnehmung der Regime)
      Xs <- s$X[, 1:8];
      ix <- seq(CFG$burn + 100, nrow(Xs), by = 5)
      extra$corr <- list(tr = cor(Xs[i_tr, ]), te = cor(Xs[i_te, ]),
                         roll = data.frame(cell = spec$id, t = ix - CFG$burn, r = sapply(ix, function(k) cor(Xs[(k - 99):k, 1], Xs[(k - 99):k, 2]))))
    }
    nm_t <- if (spec$exp == "T2") "ERF (F_int+F_ext)" else "ERF (F_int)"            # Surrogat-Baum für den ERF-Quantilverlauf
    if (!is.null(M[[nm_t]])) tryCatch({
      dat <- as.data.frame(M[[nm_t]]$Fte); dat$y <- log(pmax(M[[nm_t]]$Q[, jl], 1e-3))
      tr <- rpart::rpart(y ~ ., dat, control = rpart::rpart.control(maxdepth = 3, cp = 0.005, minbucket = 30))
      nid <- as.integer(rownames(tr$frame))[tr$where]; blk <- cut(tt, 4, labels = FALSE)
      tab <- as.data.frame(prop.table(table(block = blk, node = nid), 1), responseName = "share")
      extra$tree <- list(cell = spec$id, method = nm_t, txt = tree_txt(tr),
                         r2 = 1 - sum((dat$y - predict(tr))^2) / sum((dat$y - mean(dat$y))^2),
                         phase = tab, qblock = tapply(exp(dat$y), blk, mean))
    }, error = function(e) message("  ", spec$id, " Baum: ", conditionMessage(e)))
  }
  list(rows = rows, line = line, sel = M[["GARCH-EVT-L1"]]$sel, beta = M[["GARCH-EVT-L1"]]$beta, gsd = s$gsd,
       imp = imp, pd = pd, gpar = gpar, extra = extra)
}

# ---- Zusammenfassung mit Bootstrap-CI (Verhältnis der Wurzel-MSE zu GARCH-EVT) ---
boot_ratio <- function(a, b, B) {
  ok <- is.finite(a) & is.finite(b); a <- a[ok]; b <- b[ok]; n <- length(a)
  if (n < 5) return(c(NA_real_, NA_real_, NA_real_))
  bs <- replicate(B, { i <- sample.int(n, n, TRUE); sqrt(mean(a[i]) / mean(b[i])) })
  c(sqrt(mean(a) / mean(b)), quantile(bs, c(0.025, 0.975), names = FALSE))
}

summarise_all <- function(R) {
  out <- list()
  for (cell in unique(R$cell)) for (tau in CFG$taus) for (rf in CFG$refs) {
    d <- R[R$cell == cell & R$tau == tau, ]
    ref <- setNames(d$rmse[d$method == rf]^2, d$rep[d$method == rf])
    for (m in unique(d$method)) {
      dm <- d[d$method == m, ]; mm <- setNames(dm$rmse^2, dm$rep)
      r <- intersect(names(mm), names(ref))
      br <- if (m == rf) c(1, NA, NA) else boot_ratio(mm[r], ref[r], CFG$n_boot)
      out[[length(out) + 1]] <- data.frame(
        cell = cell, tau = tau, ref = rf, method = m, info = dm$info[1], n_rep = nrow(dm),
        rmse_abs = sqrt(mean(dm$rmse^2, na.rm = TRUE)), ratio = br[1], lo = br[2], hi = br[3],
        qloss_rel = mean(dm$qloss, na.rm = TRUE), viol = mean(dm$viol, na.rm = TRUE),
        kup_rej = mean(dm$kup_p < 0.05, na.rm = TRUE), cc_rej = mean(dm$cc_p < 0.05, na.rm = TRUE))
    }
  }
  do.call(rbind, out)
}

# ---- DGP-Validierung (langer Pfad) ----------------------------------------------
block_theta <- function(x, b = 500) {                # Sliding-Blocks-Schätzer (Berghaus & Bücher 2018), OHNE Bias-Korrektur
  n <- length(x); r <- rank(x, ties.method = "average") / (n + 1)    # theta = 1 / (b * mean(-log F_n(M_b)))
  g <- (seq_len(n) - 1) %/% b
  pre <- ave(r, g, FUN = cummax); suf <- ave(r, g, FUN = function(v) rev(cummax(rev(v))))
  i <- seq_len(n - b + 1)
  1 / (b * mean(-log(pmax(suf[i], pre[i + b - 1]))))
}

validate_dgp <- function() {
  rows <- list(); n <- CFG$n_long + CFG$burn
  for (d in c("A", "B", "C")) {
    set.seed(CFG$seed); s <- if (d == "C") sim_regime(n, P$C) else sim_garch(n, P[[d]])
    L <- s$L[-seq_len(CFG$burn)]; ii <- CFG$burn + seq_along(L)
    m2 <- mean((L - mean(L))^2); u <- unname(quantile(L, 0.95)); f <- gpd_fit(L[L > u] - u)
    sub <- if (d == "C") sort(sample(ii, 5000)) else ii           # Hamilton-Oracle ist langsam -> Teilstichprobe
    Qo <- oracle_q(s, sub, CFG$taus); viol <- sapply(seq_along(CFG$taus), function(j) mean(s$L[sub] > Qo[, j]))
    rows[[d]] <- data.frame(dgp = d,
                            statistic = c("Std.abw. L", "Schiefe der Renditen (−Schiefe L)", "Exzesskurtosis",
                                          "GPD-ξ (u = 95 %-Quantil)", "Extremalindex θ (Blöcke, b = 500)",
                                          paste0("Oracle-Verletzungsrate ", 100 * CFG$taus, " %")),
                            sim = c(sd(L), -mean((L - mean(L))^3) / m2^1.5, mean((L - mean(L))^4) / m2^2 - 3, f[["xi"]],
                                    block_theta(L), viol),
                            target = c(1.21, -0.36, 10.0, 0.38, 0.20, 1 - CFG$taus))
  }
  do.call(rbind, rows)
}

# ---- Hauptlauf --------------------------------------------------------------------
if (Sys.getenv("NO_MAIN") != "1") {                       # NO_MAIN=1: nur Funktionen laden (für 04_penalty.R)
  if (Sys.getenv("ONLY_VALIDATE") == "1") {              # nur DGP-Validierung (schnell), kein Simulationslauf
    options(width = 140); print(validate_dgp(), digits = 3); stop("ONLY_VALIDATE: fertig", call. = FALSE)
  }
  t0 <- Sys.time(); RAW <- list(); LINE <- list(); SEL <- list(); SIG <- list()
  IMP <- list(); PD <- list(); GP <- list(); L1 <- list(); EG <- list(); CORR <- list(); ROLL <- list(); TREE <- list()
  truth_gp <- function(spec) {                         # (Pseudo-)Wahrheit der GARCH-Parameter, NA wo es keine gibt
    tr <- c(mu = NA, ar1 = NA, omega = NA, alpha1 = NA, beta1 = NA, persist = NA)
    if (spec$exp == "T1" && spec$dgp == "A") { p <- P$A; tr[] <- c(p$mu, p$phi, p$omega, p$alpha, p$beta, p$alpha + p$beta) }
    if (spec$exp == "T1" && spec$dgp == "B") { tr[c("mu", "ar1")] <- c(P$B$mu, P$B$phi) }
    if (spec$exp == "T2") { p <- P$T2; tr[] <- c(p$mu, p$phi, p$omega_h, p$alpha_h, p$beta_h, p$alpha_h + p$beta_h) }
    tr
  }
  agg <- function(D, by) { if (is.null(D) || !nrow(D)) return(NULL)
    a <- aggregate(D[[ncol(D)]], D[by], function(v) mean(v, na.rm = TRUE)); b <- aggregate(D[[ncol(D)]], D[by], function(v) sd(v, na.rm = TRUE))
    a$sd <- b$x; names(a)[names(a) == "x"] <- "mean"; a }
  for (ci in seq_along(CELLS)) {
    spec <- CELLS[[ci]]; message(sprintf("[%s] Zelle %d/%d: %s", format(Sys.time(), "%H:%M"), ci, length(CELLS), spec$id))
    f <- function(r) run_rep(spec, r, ci)
    res <- if (CFG$cores > 1) parallel::mclapply(seq_len(CFG$n_rep), f, mc.cores = CFG$cores) else lapply(seq_len(CFG$n_rep), f)
    res <- Filter(function(x) is.list(x) && !is.null(x$rows), res)
    RAW[[ci]] <- do.call(rbind, lapply(res, `[[`, "rows"))
    LINE[[spec$id]] <- res[[1]]$line
    sl <- Filter(Negate(is.null), lapply(res, `[[`, "sel"))
    if (length(sl)) SEL[[spec$id]] <- data.frame(cell = spec$id, var = paste0("X", seq_along(sl[[1]])), freq = rowMeans(do.call(cbind, sl)))
    bl <- Filter(Negate(is.null), lapply(res, `[[`, "beta"))
    if (length(bl)) { B <- do.call(cbind, bl); tb <- if (!is.null(spec$g) && spec$g == "lin") c(0.5, 0.25, rep(0, nrow(B) - 2)) else rep(NA_real_, nrow(B))
    L1[[spec$id]] <- data.frame(cell = spec$id, var = paste0("X", seq_len(nrow(B))), mean = rowMeans(B), sd = apply(B, 1, sd), truth = tb) }
    if (spec$exp == "T2") SIG[[spec$id]] <- data.frame(cell = spec$id, sd_g_half = res[[1]]$gsd)
    im <- do.call(rbind, lapply(res, `[[`, "imp")); if (!is.null(im)) IMP[[spec$id]] <- agg(im, c("cell", "method", "var"))
    pdd <- do.call(rbind, lapply(res, `[[`, "pd"))
    if (!is.null(pdd)) { a <- aggregate(cbind(est, truth) ~ cell + method + x, pdd, mean); PD[[spec$id]] <- a }
    gp <- do.call(rbind, lapply(res, `[[`, "gpar"))
    if (!is.null(gp)) { a <- agg(gp, c("cell", "par")); tg <- truth_gp(spec); a$truth <- tg[as.character(a$par)]; GP[[spec$id]] <- a }
    ex <- res[[1]]$extra
    if (!is.null(ex$egam)) EG[[spec$id]] <- ex$egam
    if (!is.null(ex$corr)) { CORR[[spec$id]] <- ex$corr[c("tr", "te")]; ROLL[[spec$id]] <- ex$corr$roll }
    if (!is.null(ex$tree)) TREE[[spec$id]] <- ex$tree
  }
  RAW <- do.call(rbind, RAW)
  message("Validierung …"); VALID <- validate_dgp()
  message("Zusammenfassung …"); SUMM <- summarise_all(RAW)
  cb <- function(L) if (length(L)) do.call(rbind, L) else NULL

  dir.create("app/data", showWarnings = FALSE, recursive = TRUE)
  saveRDS(list(cfg = c(CFG[c("n_rep", "n_te", "taus", "tau0", "tau_plot", "ref", "refs")], list(params = P, created = Sys.Date(), n_tr = 2000L)),
               summ = SUMM, line = LINE, valid = VALID, signal = cb(SIG), sel = cb(SEL),
               imp = cb(IMP), pd = cb(PD), gpar = cb(GP), l1 = cb(L1), egam = cb(EG), corr = CORR, roll = cb(ROLL), tree = TREE,
               cells = vapply(CELLS, function(x) x$id, "")),
          "app/data/simulation.rds", compress = "xz")
  write.csv(RAW, "scripts/simulation_raw.csv", row.names = FALSE)
  message("✓ app/data/simulation.rds geschrieben (", round(difftime(Sys.time(), t0, units = "mins"), 1), " min)")
}
