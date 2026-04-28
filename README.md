# Empirical Analysis of Government Spending and Economic Growth: Greece vs Germany

**Author:** Styliani Katsimpali
**Context:** Econometrics 2, MSc in Econometrics and Data Analysis (22-01-2026)

## Abstract
This project explores the short-term and long-term interactions between fiscal policy and economic activity. It examines two distinct economic models within the EU: Greece, an economy that underwent a deep and prolonged crisis, and Germany, the largest and most stable economy in the Eurozone.

## Data
* **Source:** World Bank
* **Period:** 1970–2023 (Annual macroeconomic data)
* **Variables:** Gross Domestic Product (GDP) and General Government Final Consumption Expenditure (GovExp), both log-transformed.

## Methodology
The econometric analysis is based on time series data and includes the following steps:
* Stationarity checks using Augmented Dickey-Fuller (ADF) tests.
* Cointegration testing (Engle-Granger methodology) to identify long-term relationships.
* Error Correction Models (ECM) to capture short-term and long-term dynamics.
* Granger Causality tests to determine the direction of causality.

## Key Findings
* **Greece:** A long-term cointegration relationship was confirmed. In the short term, public spending drives economic activity (GovExp -> GDP), indicating an active fiscal policy. The long-term error correction term is small but statistically significant.
* **Germany:** No cointegration was found in the standard relationship, but it exists in the reverse model (logGovExp ~ logGDP). GDP drives public spending in the short term (GDP -> GovExp), suggesting a more adaptive and disciplined fiscal policy.
* **Conclusion:** The effectiveness and role of fiscal policy depend heavily on the institutional characteristics, the level of fiscal discipline, and the specific economic environment, which is consistent with international literature.

## How to Run the Code
To run the `analysis.R` script and reproduce the results, the following R packages are required:
`readxl`, `dplyr`, `tidyr`, `stringr`, `urca`, `vars`, `caTools`, `lmtest`, `dynlm`.
