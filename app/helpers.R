# =============================================================================
#  helpers.R – Rechen- und Plotfunktionen für die App
#  Nur Base-R + dplyr/ggplot2, damit alles in Shinylive (webR) läuft.
# =============================================================================

# ---- Darstellung -------------------------------------------------------------
COL <- list(line = "#2C3E50", accent = "#C0392B", ci = "#3498DB", grey = "grey60")

THEME <- ggplot2::theme_minimal(base_size = 12) +
  ggplot2::theme(
    strip.text       = ggplot2::element_text(face = "bold", hjust = 0),
    panel.grid.minor = ggplot2::element_blank(),
    legend.position  = "bottom"
  )

SERIES <- c("Price"                      = "price",
            "Log return (%)"             = "ret",
            "|Return|"                   = "abs",
            "Return²"                    = "sq",
            "Std. residuals (GJR-GARCH)" = "resid")

series_label <- function(s) names(SERIES)[SERIES == s]

add_value <- function(d, series) {
  d$value <- switch(series,
                    price = d$price,
                    ret   = d$ret,
                    abs   = abs(d$ret),
                    sq    = d$ret^2,
                    resid = d$resid)
  d
}

# Liste je Index -> ein Data Frame mit Spalte "index"
bind_idx <- function(lst, f) {
  out <- lapply(names(lst), function(nm) {
    r <- f(lst[[nm]])
    if (is.null(r) || nrow(r) == 0) return(NULL)
    r$index <- nm
    r
  })
  dplyr::bind_rows(out)
}

# ---- Kennzahlen --------------------------------------------------------------
summary_stats <- function(x) {
  x  <- x[is.finite(x)]
  n  <- length(x); m <- mean(x); s <- sd(x); se <- s / sqrt(n)
  tq <- qt(0.975, n - 1)
  m2 <- mean((x - m)^2)
  c(`Observations`     = n,
    `Minimum`          = min(x),
    `Quartile 1`       = unname(quantile(x, 0.25)),
    `Median`           = median(x),
    `Arithmetic mean`  = m,
    `Quartile 3`       = unname(quantile(x, 0.75)),
    `Maximum`          = max(x),
    `SE mean`          = se,
    `LCL mean (0.95)`  = m - tq * se,
    `UCL mean (0.95)`  = m + tq * se,
    `Variance`         = s^2,
    `Stdev`            = s,
    `Skewness`         = mean((x - m)^3) / m2^1.5,
    `Excess kurtosis`  = mean((x - m)^4) / m2^2 - 3)
}

fmt_stats <- function(mat) {
  out <- apply(mat, 2, function(v) {
    c(format(v[1], big.mark = ","), formatC(v[-1], digits = 4, format = "f"))
  })
  data.frame(Statistic = rownames(mat), out, check.names = FALSE)
}

# ---- Tests -------------------------------------------------------------------
fmt_p <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))

# ADF mit Konstante; p-Wert interpoliert aus kritischen Werten (n groß)
adf_test <- function(y, k = trunc((length(y) - 1)^(1 / 3))) {
  N    <- length(y); dy <- diff(y); j <- (k + 1):(N - 1)
  lags <- sapply(seq_len(k), function(l) dy[j - l])
  fit  <- lm(dy[j] ~ y[j] + lags)
  stat <- coef(summary(fit))[2, "t value"]
  cv <- c(-3.43, -2.86, -2.57); pv <- c(0.01, 0.05, 0.10)
  p  <- if (stat <= cv[1]) "<0.01" else if (stat >= cv[3]) ">0.10" else
          sprintf("≈%.2f", approx(cv, pv, stat)$y)
  sprintf("%.2f (p %s)", stat, p)
}

# KPSS (Level-Stationarität), Bartlett-Kern
kpss_test <- function(x, l = trunc(4 * (length(x) / 100)^0.25)) {
  n  <- length(x); e <- x - mean(x); S <- cumsum(e)
  s2 <- sum(e^2) / n
  for (s in seq_len(l)) s2 <- s2 + 2 / n * (1 - s / (l + 1)) * sum(e[(s + 1):n] * e[1:(n - s)])
  stat <- sum(S^2) / (n^2 * s2)
  cv <- c(0.347, 0.463, 0.574, 0.739); pv <- c(0.10, 0.05, 0.025, 0.01)
  p  <- if (stat < cv[1]) ">0.10" else if (stat > cv[4]) "<0.01" else
          sprintf("≈%.3f", approx(cv, pv, stat)$y)
  sprintf("%.3f (p %s)", stat, p)
}

# Engle ARCH-LM: e_t^2 auf q eigene Lags, n*R^2 ~ chi2(q)
arch_lm <- function(x, q = 10) {
  e2 <- (x - mean(x))^2; n <- length(e2)
  Y  <- e2[(q + 1):n]
  X  <- sapply(1:q, function(l) e2[(q + 1 - l):(n - l)])
  stat <- length(Y) * summary(lm(Y ~ X))$r.squared
  sprintf("%.1f (p %s)", stat, fmt_p(pchisq(stat, q, lower.tail = FALSE)))
}

run_tests <- function(x, lag = 10) {
  x <- x[is.finite(x)]; n <- length(x); e <- x - mean(x); m2 <- mean(e^2)
  S <- mean(e^3) / m2^1.5; K <- mean(e^4) / m2^2 - 3
  jb <- n / 6 * (S^2 + K^2 / 4)
  lb1 <- Box.test(x,   lag = lag, type = "Ljung-Box")
  lb2 <- Box.test(e^2, lag = lag, type = "Ljung-Box")
  out <- c(sprintf("%.1f (p %s)", jb, fmt_p(pchisq(jb, 2, lower.tail = FALSE))),
           adf_test(x),
           kpss_test(x),
           sprintf("%.1f (p %s)", lb1$statistic, fmt_p(lb1$p.value)),
           sprintf("%.1f (p %s)", lb2$statistic, fmt_p(lb2$p.value)),
           arch_lm(x, lag))
  names(out) <- c("Jarque-Bera (H0: normal)",
                  "ADF (H0: unit root)",
                  "KPSS (H0: stationary)",
                  paste0("Ljung-Box(", lag, ") on x (H0: no autocorr.)"),
                  paste0("Ljung-Box(", lag, ") on x² (H0: no autocorr.)"),
                  paste0("ARCH-LM(", lag, ") (H0: no ARCH)"))
  out
}

# ---- ACF / PACF --------------------------------------------------------------
acf_df <- function(x, maxlag) {
  x  <- x[is.finite(x)]
  ci <- qnorm(0.975) / sqrt(length(x))
  a  <- as.numeric(acf(x,  lag.max = maxlag, plot = FALSE)$acf)[-1]
  p  <- as.numeric(pacf(x, lag.max = maxlag, plot = FALSE)$acf)
  rbind(data.frame(lag = seq_along(a), value = a, type = "ACF",  ci = ci),
        data.frame(lag = seq_along(p), value = p, type = "PACF", ci = ci))
}

# ---- Tails -------------------------------------------------------------------
# Hill-Pfad + Reduced-Bias-Hill (Caeiro, Gomes & Pestana 2005);
# rho (tau = 0, Fraga Alves et al. 2003) und beta (Gomes & Martins 2002) bei k1 = n^0.995.
# Nur positive Werte (Verluste > 0). Gegen Paket (z. B. evt0) gegenprüfen!
hill_bc <- function(x, kmax = NULL) {
  xs <- sort(x[x > 0], decreasing = TRUE); n <- length(xs); lx <- log(xs)
  if (is.null(kmax)) kmax <- min(n - 1, max(50, floor(0.25 * n)), 2000)
  k <- seq_len(kmax)
  H <- cumsum(lx)[k] / k - lx[k + 1]

  k1 <- min(n - 1, floor(n^0.995))
  d1 <- lx[1:k1] - lx[k1 + 1]
  M1 <- mean(d1); M2 <- mean(d1^2); M3 <- mean(d1^3)
  Tn <- (log(M1) - 0.5 * log(M2 / 2)) / (0.5 * log(M2 / 2) - log(M3 / 6) / 3)
  rho <- -abs(3 * (Tn - 1) / (Tn - 3))

  i  <- 1:k1; U <- i * (lx[i] - lx[i + 1])
  dk <- function(a) mean((i / k1)^(-a))
  Dk <- function(a) mean((i / k1)^(-a) * U)
  beta <- (k1 / n)^rho * (dk(rho) * Dk(0) - Dk(rho)) / (dk(rho) * Dk(rho) - Dk(2 * rho))

  BC <- H * (1 - beta / (1 - rho) * (n / k)^rho)
  list(path = data.frame(k = k, Hill = H, `Bias-corrected` = BC, check.names = FALSE),
       rho = rho, beta = beta, n_pos = n)
}

# Pareto-Quantilplot: (-log(j/(n+1)), log X_(j)), j = 1..n (absteigend)
pareto_qq_df <- function(x) {
  xs <- sort(x[x > 0], decreasing = TRUE); n <- length(xs); j <- seq_len(n)
  data.frame(theo = -log(j / (n + 1)), emp = log(xs))
}

# Mean-Excess-Funktion mit 95%-Band
mean_excess_df <- function(x, probs = seq(0.5, 0.995, length.out = 80)) {
  us <- unique(quantile(x, probs, names = FALSE))
  dplyr::bind_rows(lapply(us, function(u) {
    ex <- x[x > u] - u
    if (length(ex) < 5) return(NULL)
    data.frame(u = u, me = mean(ex), se = sd(ex) / sqrt(length(ex)))
  }))
}

# Extremal-Index, Intervall-Schätzer (Ferro & Segers 2003)
ferro_segers <- function(x, u) {
  s <- which(x > u); N <- length(s)
  if (N < 3) return(NA_real_)
  Ti <- diff(s)
  th <- if (max(Ti) <= 2) {
    2 * sum(Ti)^2 / ((N - 1) * sum(Ti^2))
  } else {
    2 * sum(Ti - 1)^2 / ((N - 1) * sum((Ti - 1) * (Ti - 2)))
  }
  min(1, th)
}

exi_df <- function(x, probs = seq(0.80, 0.995, by = 0.005)) {
  data.frame(q = probs,
             theta = sapply(probs, function(p) ferro_segers(x, quantile(x, p, names = FALSE))))
}
