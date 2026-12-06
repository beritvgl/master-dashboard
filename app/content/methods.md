# Methoden: Extreme Quantile Regression für VaR

Belegkennzeichnung: [P] Paper gelesen (Abstract, Methodenteil, Algorithmen-Boxen, Diskussion; Beweise und Anhänge nicht), [L] Literaturübersicht, [E] eigene Einschätzung.

## Ansatz (Setup für VaR)

- Preise sind nicht stationär, daher werden Renditen bzw. Verluste modelliert.
- Zielgröße: Verlust $L_t = -r_t$, bedingtes Quantil $\mathrm{VaR}_\alpha(t) = Q_\alpha(L_t \mid X_t)$.
- Input: Verluste $L_t$ (als $Y$) plus Kovariaten $X_t$, die nur Information bis $t-1$ enthalten (Lags, Rolling-Vola, VIX).
- Gemeinsamer Kern von ERF, GBEX, EQRN, EGAM: Schwelle $u(x)$ = bedingtes Quantil auf intermediärem Niveau $\tau_0$ (in den Papern meist $\tau_0 = 0{,}8$), darüber GPD mit kovariatenabhängigen Parametern, Extrapolation auf $\tau > \tau_0$:

$$Q_x(\tau) \approx u(x) + \frac{\sigma(x)}{\xi(x)}\left[\left(\frac{1-\tau}{1-\tau_0}\right)^{-\xi(x)} - 1\right]$$

## 1. Steckbriefe der Kandidaten [P]

| Methode | Annahme an Daten | Schätzer / Kern | Tuning | Zeitreihe / VaR | Code |
|---|---|---|---|---|---|
| ERF (Gnecco et al. 2024, JASA) | $(X_i, Y_i)$ unabhängige Kopien, $X$ kompakt | GRF-Gewichte (Quantilverlust) → lokal gewichtete GPD-Likelihood; Schwelle per GRF-Quantil $\tau_n = 0{,}8$; Shape $\xi(x)$ penalisiert ($\lambda_n$). Konsistenz bewiesen | min. Knotengröße und $\lambda$ per Cross-Validation; Sensitivität bzgl. $\tau_n$ untersucht | nicht behandelt (i.i.d.); Anwendung auf Renditen nur über Lag-Kovariaten [E] | R: `erf` |
| EXQAR (Li & Wang 2019, JBES) | Lineares QAR(p): $y_t = \beta_0(\varepsilon_t) + \sum_j \beta_j(\varepsilon_t)\, y_{t-j}$ | QAR-Fit auf einem Gitter intermediärer Niveaus, Moment-Schätzer für $\gamma$, Extrapolation $\hat Q = \hat U(n/k) + \hat a(n/k)\,\frac{(k/(n p_n))^{\hat\gamma} - 1}{\hat\gamma}$ | $k$ als Rate-Bedingung; praktische Wahl offen | echte Zeitreihe (stationäres QAR); für Renditen sind lineare Lags schwach informativ [E] | – |
| GARCH-EVT (McNeil & Frey 2000, J. Emp. Finance) | AR(1)-GARCH(1,1), Innovationen i.i.d., GPD-artiger Schwanz | Quasi-ML-Fit auf Fenster $n = 1000$; GPD (MLE) auf standardisierte Residuen; $\mathrm{VaR}_q = \mu_{t+1} + \sigma_{t+1}\, z_q$; $k = 100$ Exceedances | tägliche Neuschätzung | natives VaR-Setting; Backtests S&P, DAX u. a. | Standardbausteine |
| EQRN (Pasche & Engelke 2024, AoAS) | unabhängige Daten (MLP) oder sequentielle Daten (rekurrentes Netz) | Netz $g_W(x)$ → GPD-Parameter; Verlust = GPD-Devianz, orthogonale Reparametrisierung $\nu = \sigma(1+\xi)$; Intermediärquantil als zusätzliche Kovariate | Architektur und L2 per Validation-Loss + Early Stopping | sequentielle Variante mit LSTM/GRU | R: `EQRN` |
| GBEX (Velthoen et al. 2023, Extremes) | unabhängige Kopien $(X, Y)$ | Gradient Boosting mit Regressionsbäumen für $\sigma(x), \gamma(x)$, Minimierung der GPD-Devianz; adaptive Schwelle ($\tau_0 = 0{,}8$) | Anzahl Bäume $B$ und Tiefe per Devianz-CV | nicht behandelt (i.i.d.) | R: `gbex` |
| EGAM (Youngman 2019, JASA) | glatte Abhängigkeit von wenigen Kovariaten | zweistufig: Schwelle per Quantilregression, darüber GPD mit GAM für Skala und Shape; Glättung per REML | REML (automatisch) | Zeitabhängigkeit nur über den Extremalindex | R: `evgam` |

Einordnung [E]:

- Zeitreihen-nativ: GARCH-EVT, EXQAR (linear), EQRN (rekurrent), $\ell_1$-GARCH-EVT (James et al. 2023).
- Nur mit Lag-/Vola-Kovariaten einsetzbar, i.i.d. im Paper: ERF, GBEX, EGAM.

## 2. Schritt-für-Schritt-Vergleich [P]

| Schritt | ERF | GBEX | EGAM | EQRN (sequentiell) |
|---|---|---|---|---|
| 1. Eingabe | $(X_i, Y_i)$, unabhängig | $(X_i, Y_i)$, unabhängig | (Kovariaten, $Y$), glatte Abhängigkeit | Fenster der letzten $s$ Beobachtungen $(x_j, y_j, \hat Q_j(\tau_0))$ |
| 2. Schwelle $u(x)$ | $\hat Q_x(\tau_n)$, $\tau_n = 0{,}8$, per GRF | $\hat Q_x(\tau_0)$, $\tau_0 = 0{,}8$, per QRF/GRF | Quantilregression als GAM, festes $\tau$ | $\hat Q(\tau_0)$, $\tau_0 = 0{,}8$, per rekurrentem QRNN |
| 3. Exceedances | $Z_i = (Y_i - \hat Q_{X_i}(\tau_n))_+$ | $Z_i = (Y_i - \hat Q_{X_i}(\tau_0))_+$ | $y - u > 0$ | $z_t = y_t - \hat Q_t(\tau_0)$ |
| 4. Modell für GPD-Parameter | GRF-Gewichte, lokal gewichtete GPD-Likelihood, $\xi$ penalisiert | zwei Bäume pro Runde ($\sigma, \gamma$), $B$ Runden Boosting | $\log\psi = X\beta$, $\xi = X\beta$ (Splines) | LSTM/GRU-Netz → $(\nu, \xi)$, $\sigma = \nu/(\xi+1)$ |
| 5. Zielfunktion | gewichtete GPD-Negativ-Log-Likelihood | GPD-Devianz, Gradient + Line Search | GPD-Likelihood mit Strafterm | GPD-Devianz, Mini-Batches |
| 6. Tuning | Knotengröße, $\lambda$ per CV | $B$, Tiefe, Lernrate, Blattgröße per CV | REML | Schichten, Dimension, L2, Early Stopping |
| 7. Vorhersage $Q(\tau)$ | $u(x) + \frac{\hat\sigma}{\hat\xi}\left[\left(\frac{1-\tau}{1-\tau_n}\right)^{-\hat\xi} - 1\right]$ | gleiche Formel | gleiche Formel | gleiche Formel |
| 8. Zeitreihe | nein, i.i.d. | nein, i.i.d. | nur über Extremalindex | ja, über Fenster und Rekurrenz |

- Kern ist Schritt 4: Gewichte (ERF), Bäume (GBEX), Splines (EGAM), Netz (EQRN).
- Nur EQRN speist das Intermediärquantil als zusätzliche Eingabe ein und behandelt Zeitabhängigkeit im Modell selbst.
- ERF und GBEX tunen über die GPD-Devianz statt über den Pinball-Loss.

## 3. Baselines

| Methode | Kurzbeschreibung |
|---|---|
| Unbedingte GPD | konstante GPD-Parameter $(\sigma, \xi)$ über einer Schwelle; ignoriert Kovariaten |
| Semikonditionale GPD | Kovariaten nur für das intermediäre Quantil (Pasche & Engelke 2024) |
| GARCH-EVT | GARCH filtert die Volatilität, dann GPD auf standardisierte Residuen (McNeil & Frey 2000) |
| $\ell_1$-GARCH-EVT | GARCH-EVT mit log-linearer GPD-Skala in Kovariaten und Lasso-Auswahl (James et al. 2023) |

## 4. GARCH-EVT (McNeil & Frey 2000)

Modell:

$$R_t = \mu_t + \sigma_t Z_t, \qquad \mu_t = \lambda R_{t-1}, \qquad \sigma_t^2 = \alpha_0 + \alpha_1 \varepsilon_{t-1}^2 + \beta \sigma_{t-1}^2$$

- Schritt 1: GARCH(1,1) per Quasi-ML auf dem Fenster; liefert Residuen und Prognosen $\mu_{t+1}, \sigma_{t+1}$.
- Schritt 2: GPD auf die Residuen über konstanter Schwelle $u$; daraus $\mathrm{VaR}(Z_q)$.
- Ergebnis:

$$\mathrm{VaR}_q = \mu_{t+1} + \sigma_{t+1} \cdot \mathrm{VaR}(Z_q)$$

Statisches POT-VaR ($n$ Beobachtungen, $N_u$ Exceedances):

$$\mathrm{VaR}_p = u + \frac{\hat\sigma}{\hat\xi}\left[\left(\frac{n}{N_u}\, p\right)^{-\hat\xi} - 1\right]$$

## 5. $\ell_1$-regularisiertes GARCH-EVT (James, Leung, Leung & Prokhorov 2023) [P]

| Schritt | $\ell_1$-GARCH-EVT |
|---|---|
| 1. Eingabe | $Y_t$ = negative Log-Rendite; standardisierte Kovariaten $x_t$ |
| 2. Vola-Filter | AR(1)-GJR-GARCH(1,1) |
| 3. Schwelle | konstant, ≈ 90 %-Quantil der standardisierten Residuen |
| 4. Exceedances | $z_i$ = Residuum $- u$ |
| 5. GPD-Skala | $\sigma_t = \exp(\nu + x_t^\top \beta)$, $\xi$ konstant, $0 < \xi < 1$ |
| 6. Zielfunktion | $-\tilde\ell(\xi, \nu, \beta) + \lambda \lVert \beta \rVert_1$ |
| 7. Relaxed Lasso | $\beta_{\text{relaxed}} = \phi\, \beta_{\ell_1} + (1 - \phi)\, \beta_{\text{ML,aktiv}}$ |
| 8. Tuning | 5-fold CV über $\lambda$ und $\phi$ |
| 9. VaR | $\mathrm{VaR}_{t+1} = \hat\mu_{t+1} + \hat\upsilon_{t+1}\, \hat F_\eta^{-1}(\alpha)$ |

- Kovariaten wirken nur auf die GPD-Skala, nicht auf die Volatilitätsgleichung (Unterschied zu GARCH-X).
- Laut Paper in Krisenphasen deutlich genauere VaR/ES-Prognosen als klassisches GARCH-EVT.
