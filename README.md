# FTSE MIB Time Series Analysis

Full-cycle time series analysis of the FTSE MIB index using 20 years 
of daily data (2005–2025), covering return modeling and volatility forecasting.

## Structure
- `FTSEMIB_analysis.R` — full R script
- `FTSEMIB_report.pdf` — complete report with output and commentary

## Topics covered
- Log-return computation and missing value handling
- Descriptive analysis and normality testing (Jarque-Bera)
- ARMA model selection via AIC/BIC grid search
- Out-of-sample return forecasting (WN model, h = 250)
- Volatility clustering diagnostics (ARCH-LM, Ljung-Box)
- GARCH-class model estimation: sGARCH(1,1), GJR-GARCH(1,1), EGARCH(1,1)
- Rolling 1-step-ahead volatility forecasting (RMSE, QLIKE)

## Requirements
R packages: quantmod, rugarch, forecast, fBasics, FinTS, xts, zoo, tseries

## Author
Angelo Schillaci — Master in Corporate Finance, University of Catania
A.A. 2025/2026
