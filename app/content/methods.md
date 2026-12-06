# Methoden: Extreme Quantile Regression für VaR

Belegkennzeichnung: [P] Paper gelesen (Abstract, Methodenteil, Algorithmen-Boxen, Diskussion; Beweise und Anhänge nicht), [L] Literaturübersicht, [E] eigene Einschätzung.

## Ansatz (Setup für VaR)

- Preise sind nicht stationär, daher werden Renditen bzw. Verluste modelliert.
- Zielgröße: Verlust L_t = -r_t, bedingtes Quantil VaR_α(t) = Q_α(L_t | X_t).
- Input: Verluste L_t (als Y) plus Kovariaten X_t, die nur Information bis t-1 enthalten (Lags, Rolling-Vola, VIX).
- Gemeinsamer Kern von ERF, GBEX, EQRN, EGAM: Schwelle u(x) = bedingtes Quantil auf intermediärem Niveau τ0 (in den Papern meist τ0 = 0,8), darüber GPD mit kovariatenabhängigen Parametern, Extrapolation auf τ > τ0 über Q(τ) ≈ u + (σ/ξ)·(((1-τ)/(1-τ0))^(-ξ) - 1).

## 1. Steckbriefe der Kandidaten [P]

| Methode | Annahme an Daten | Schätzer / Kern | Tuning | Zeitreihe / VaR | Code |
|---|---|---|---|---|---|
| ERF (Gnecco et al. 2024, JASA) | (X_i, Y_i) unabhängige Kopien, X kompakt | GRF-Gewichte (Quantilverlust) → lokal gewichtete GPD-Likelihood; Schwelle per GRF-Quantil τ_n = 0,8; Shape-Parameter ξ(x) penalisiert (λ_n). Konsistenz bewiesen | min. Knotengröße und λ per Cross-Validation; Sensitivität bzgl. τ_n untersucht | nicht behandelt (i.i.d.); Anwendung auf Renditen nur über Lag-Kovariaten [E] | R: `erf` |
| EXQAR (Li & Wang 2019, JBES) | Lineares QAR(p): y_t = β_0(ε_t) + Σ β_j(ε_t) y_{t-j} | QAR-Fit auf einem Gitter intermediärer Niveaus, Moment-Schätzer für den Extremwertindex γ, Extrapolation Q̂ = Û(n/k) + â(n/k)·((k/(n p_n))^γ̂ - 1)/γ̂ | k als Rate-Bedingung; praktische Wahl offen | echte Zeitreihe (stationäres QAR); für Renditen sind lineare Lags schwach informativ [E] | – |
| GARCH-EVT (McNeil & Frey 2000, J. Emp. Finance) | AR(1)-GARCH(1,1), Innovationen i.i.d., GPD-artiger Schwanz | Pseudo-ML-Fit auf Fenster n = 1000; GPD (MLE) auf standardisierte Residuen; VaR_q = μ_{t+1} + σ_{t+1}·z_q; k = 100 Exceedances | tägliche Neuschätzung | natives VaR-Setting; Backtests S&P, DAX u. a. | Standardbausteine |
| EQRN (Pasche & Engelke 2024, AoAS) | unabhängige Daten (MLP) oder sequentielle Daten (rekurrentes Netz) | Netz g_W(x) → GPD-Parameter; Verlust = GPD-Devianz, orthogonale Reparametrisierung (ν = σ(1+ξ)); Intermediärquantil als zusätzliche Kovariate | Architektur und L2 per Validation-Loss + Early Stopping | sequentielle Variante mit LSTM/GRU | R: `EQRN` |
| GBEX (Velthoen et al. 2023, Extremes) | unabhängige Kopien (X, Y) | Gradient Boosting mit Regressionsbäumen für σ(x), γ(x), Minimierung der GPD-Devianz; adaptive Schwelle (τ0 = 0,8) | Anzahl Bäume B und Tiefe per Devianz-CV | nicht behandelt (i.i.d.) | R: `gbex` |
| EGAM (Youngman 2019, JASA) | glatte Abhängigkeit von wenigen Kovariaten | zweistufig: Schwelle per Quantilregression, darüber GPD mit GAM für Skala und Shape; Glättung per REML | REML (automatisch) | Zeitabhängigkeit nur über den Extremalindex | R: `evgam` |

Einordnung [E]:

- Zeitreihen-nativ: GARCH-EVT, EXQAR (linear), EQRN (rekurrent), ℓ1-GARCH-EVT (James et al. 2023).
- Nur mit Lag-/Vola-Kovariaten einsetzbar, i.i.d. im Paper: ERF, GBEX, EGAM.

## 2. Schritt-für-Schritt-Vergleich [P]

| Schritt | ERF | GBEX | EGAM | EQRN (sequentiell) |
|---|---|---|---|---|
| 1. Eingabe | (X_i, Y_i), unabhängig | (X_i, Y_i), unabhängig | (Kovariaten, Y), glatte Abhängigkeit | Fenster der letzten s Beobachtungen (x_j, y_j, Q̂_j(τ0)) |
| 2. Schwelle u(x) | Q̂_x(τ_n), τ_n = 0,8, per GRF | Q̂_x(τ0), τ0 = 0,8, per QRF/GRF | Quantilregression als GAM, festes τ | Q̂(τ0), τ0 = 0,8, per rekurrentem QRNN |
| 3. Exceedances | Z_i = (Y_i - Q̂_{X_i}(τ_n))₊ | Z_i = (Y_i - Q̂_{X_i}(τ0))₊ | y - u > 0 | z_t = y_t - Q̂_t(τ0) |
| 4. Modell für GPD-Parameter | GRF-Gewichte, lokal gewichtete GPD-Likelihood, ξ penalisiert | zwei Bäume pro Runde (σ, γ), B Runden Boosting | log ψ = Xβ, ξ = Xβ (Splines) | LSTM/GRU-Netz → (ν, ξ), σ = ν/(ξ+1) |
| 5. Zielfunktion | gewichtete GPD-Negativ-Log-Likelihood | GPD-Devianz, Gradient + Line Search | GPD-Likelihood mit Strafterm | GPD-Devianz, Mini-Batches |
| 6. Tuning | Knotengröße, λ per CV | B, Tiefe, Lernrate, Blattgröße per CV | REML | Schichten, Dimension, L2, Early Stopping |
| 7. Vorhersage Q(τ) | u(x) + σ̂/ξ̂ · (((1-τ)/(1-τ_n))^(-ξ̂) - 1) | gleiche Formel | gleiche Formel | gleiche Formel |
| 8. Zeitreihe | nein, i.i.d. | nein, i.i.d. | nur über Extremalindex | ja, über Fenster und Rekurrenz |

- Kern ist Schritt 4: Gewichte (ERF), Bäume (GBEX), Splines (EGAM), Netz (EQRN).
- Nur EQRN speist das Intermediärquantil als zusätzliche Eingabe ein und behandelt Zeitabhängigkeit im Modell selbst.
- ERF und GBEX tunen über die GPD-Devianz statt über den Pinball-Loss.

## 3. Baselines

| Methode | Kurzbeschreibung |
|---|---|
| Unbedingte GPD | konstante GPD-Parameter (σ, ξ) über einer Schwelle; ignoriert Kovariaten |
| Semikonditionale GPD | Kovariaten nur für das intermediäre Quantil (Pasche & Engelke 2024) |
| GARCH-EVT | GARCH filtert die Volatilität, dann GPD auf standardisierte Residuen (McNeil & Frey 2000) |
| ℓ1-GARCH-EVT | GARCH-EVT mit log-linearer GPD-Skala in Kovariaten und Lasso-Auswahl (James et al. 2023) |

## 4. GARCH-EVT (McNeil & Frey 2000)

- Modell: R_t = μ_t + σ_t Z_t; μ_t = λ R_{t-1}; σ_t² = α_0 + α_1 ε²_{t-1} + β σ²_{t-1}
- Schritt 1: GARCH(1,1) per Quasi-ML auf dem Fenster; liefert Residuen und Prognosen μ_{t+1}, σ_{t+1}
- Schritt 2: GPD auf die Residuen über konstanter Schwelle u; daraus VaR(Z_q)
- Ergebnis: VaR_q = μ_{t+1} + σ_{t+1} · VaR(Z_q)
- Statisches POT-VaR: VaR_p = u + (σ̂/ξ̂) · ((n/N_u · p)^(-ξ̂) - 1)

## 5. ℓ1-regularisiertes GARCH-EVT (James, Leung, Leung & Prokhorov 2023) [P]

| Schritt | ℓ1-GARCH-EVT |
|---|---|
| 1. Eingabe | Y_t = negative Log-Rendite; standardisierte Kovariaten x_t |
| 2. Vola-Filter | AR(1)-GJR-GARCH(1,1) |
| 3. Schwelle | konstant, ≈ 90 %-Quantil der standardisierten Residuen |
| 4. Exceedances | z_i = Residuum - u |
| 5. GPD-Skala | σ_t = exp(ν + x_tᵀβ), ξ konstant, 0 < ξ < 1 |
| 6. Zielfunktion | -ℓ̃(ξ, ν, β) + λ·‖β‖₁ |
| 7. Relaxed Lasso | β_relaxed = φ·β_ℓ1 + (1 - φ)·β_ML,aktiv |
| 8. Tuning | 5-fold CV über λ und φ |
| 9. VaR | VaR_{t+1} = μ̂_{t+1} + υ̂_{t+1} · F̂_η^{-1}(α) |

- Kovariaten wirken nur auf die GPD-Skala, nicht auf die Volatilitätsgleichung (Unterschied zu GARCH-X).
- Laut Paper in Krisenphasen deutlich genauere VaR/ES-Prognosen als klassisches GARCH-EVT.
