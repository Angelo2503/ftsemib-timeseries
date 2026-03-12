# ============================================================
# FTSE MIB Time Series Analysis
# Author: Angelo Schillaci
# Date: 2025-12-06
# ============================================================

# ============================================================
# 1. FTSEMIB
# ============================================================

# ---- Libraries ----
library(quantmod)
library(xts)
library(fBasics)
library(fGarch)
library(tseries)
library(rugarch)
library(highfrequency)
library(zoo)
library(FinTS)
library(forecast)
library(rugarch)

# ---- Download FTSE MIB data from Yahoo Finance ----
mib <- getSymbols("FTSEMIB.MI",
                  src = "yahoo",
                  from = "2005-01-01",
                  to   = "2025-01-01",
                  auto.assign = FALSE)

head(mib)
tail(mib)

plot(mib$FTSEMIB.MI.Adjusted, main = "FTSE MIB - Adjusted Prices")

# ---- Returns ----
ret <- makeReturns(mib$FTSEMIB.MI.Adjusted)
ret <- ret[-1] * 100
range(ret, na.rm = TRUE)

plot(ret, main = "FTSE MIB - Daily Returns (%)", ylim = c(-19, 12))

# ---- Check NA values and interpolate ----
sum(is.na(ret))

ret <- na.approx(ret)

sum(is.na(ret))

# ============================================================
# 2. DESCRIPTIVE ANALYSIS
# ============================================================

# ---- Basic statistics ----
basicStats(ret)

# ---- Empirical vs Parametric Densities ----
plot(density(ret, kernel = "gaussian"),
     main = "Empirical vs Parametric Densities of FTSE MIB Returns",
     xlab = "Returns (%)",
     ylab = "Density",
     lwd = 2,
     col = "black")

x <- seq(min(ret), max(ret), length.out = 1000)

lines(x, dnorm(x, mean(ret), sd(ret)),
      lwd = 2, lty = 2, col = "blue")

lines(x,
      dstd((x - mean(ret)) / sd(ret), nu = 3) / sd(ret),
      lwd = 2.5, lty = 3, col = "red")

legend("topright",
       legend = c("Empirical (Kernel)", "Gaussian", "t-Student (nu = 3)"),
       lwd = 2,
       lty = c(1, 2, 3),
       col = c("black", "blue", "red"))

# ---- Normality tests ----
jarque.bera.test(as.numeric(ret))

# ============================================================
# 3. RETURN ANALYSIS
# ============================================================

# ---- ACF and PACF ----
acf(ret, main = "ACF Returns", na.action = na.pass)

pacf(ret, main = "PACF Returns", na.action = na.pass)

# ---- Whiteness tests (Ljung-Box) ----
Box.test(as.numeric(ret), lag = 10, type = "Ljung-Box")
Box.test(as.numeric(ret), lag = 20, type = "Ljung-Box")

# ---- Mean equation selection (AR/MA/ARMA) using AIC/BIC ----
maxOrder <- 4

results <- data.frame(
  model = character(),
  p = integer(),
  q = integer(),
  AIC = numeric(),
  BIC = numeric(),
  stringsAsFactors = FALSE
)

for (p in 0:maxOrder) {
  for (q in 0:maxOrder) {

    if (p == 0 & q == 0) {

      fit <- try(
        arima(ret, order = c(0,0,0),
              include.mean = FALSE,
              method = "ML"),
        silent = TRUE
      )

      if (!inherits(fit, "try-error")) {
        results <- rbind(results,
                         data.frame(model = "WN",
                                    p = 0, q = 0,
                                    AIC = AIC(fit),
                                    BIC = BIC(fit)))
      }

    } else {

      fit <- try(
        arima(ret, order = c(p,0,q),
              include.mean = FALSE,
              method = "ML"),
        silent = TRUE
      )

      if (!inherits(fit, "try-error")) {
        results <- rbind(results,
                         data.frame(model = paste0("ARMA(",p,",",q,")"),
                                    p = p, q = q,
                                    AIC = AIC(fit),
                                    BIC = BIC(fit)))
      }
    }
  }
}

# ---- Top 3 models by AIC and BIC ----
results_AIC <- results[order(results$AIC), ]
results_BIC <- results[order(results$BIC), ]

top3_AIC <- head(results_AIC, 3)[,1:4]
top3_BIC <- head(results_BIC, 3)[, c(1, 2, 3, 5)]

print(top3_AIC)
print(top3_BIC)

# ---- Plot AIC and BIC ----
IC_all <- results[order(results$p + results$q), ]
IC_all$idx <- 1:nrow(IC_all)

plot(IC_all$idx, IC_all$AIC,
     type = "b", pch = 19, col = "blue",
     xaxt = "n",
     xlab = "Model",
     ylab = "AIC",
     main = "AIC for all models")

axis(1,
     at = IC_all$idx,
     labels = IC_all$model,
     las = 2,
     cex.axis = 0.6)

points(IC_all$idx[which.min(IC_all$AIC)],
       min(IC_all$AIC),
       pch = 19, col = "red", cex = 1.5)
legend("bottomleft",
       legend = c("AIC", "Minimum AIC"),
       col = c("blue", "red"),
       pch = c(19, 19),
       pt.cex = c(1, 1.5),
       bty = "n")

plot(IC_all$idx, IC_all$BIC,
     type = "b", pch = 17, col = "darkgreen",
     xaxt = "n",
     xlab = "Model",
     ylab = "BIC",
     main = "BIC for all models")

axis(1,
     at = IC_all$idx,
     labels = IC_all$model,
     las = 2,
     cex.axis = 0.6)

points(IC_all$idx[which.min(IC_all$BIC)],
       min(IC_all$BIC),
       pch = 17, col = "red", cex = 1.5)
legend("topleft",
       legend = c("BIC", "Minimum BIC"),
       col = c("darkgreen", "red"),
       pch = c(17, 17),
       pt.cex = c(1, 1.5),
       bty = "n")

# ---- Return Forecasting ----
ret_ts <- ts(as.numeric(ret), frequency = 252)

T <- length(ret_ts)
h <- 250

ret_in  <- ret_ts[1:(T-h)]
ret_out <- ret_ts[(T-h+1):T]

fit_wn <- Arima(ret_in,
                order = c(0,0,0),
                include.mean = FALSE,
                method = "ML")

fit_wn

# Forecast
fc_wn <- forecast(fit_wn, h = h)

# Plot forecast
plot(fc_wn,
     main = "FTSE MIB Returns Forecast (White Noise)",
     xlab = "Time", ylab = "Returns (%)")

plot(fc_wn,
     main = "FTSE MIB Returns Forecast (White Noise)",
     xlab = "Time", ylab = "Returns (%)",
     include = 500)

# Evaluate forecast accuracy
errors <- as.numeric(ret_out) - as.numeric(fc_wn$mean)

ME   <- mean(errors)
RMSE <- sqrt(mean(errors^2))

data.frame(
  ME   = ME,
  RMSE = RMSE
)

# ============================================================
# 4. VOLATILITY ANALYSIS
# ============================================================

# ---- Squared returns correlogram ----
acf(ret^2, main = "ACF Squared Returns", na.action = na.pass)

pacf(ret^2, main = "PACF Squared Returns", na.action = na.pass)

# ---- Ljung-Box on squared returns ----
Box.test(as.numeric(ret^2), lag = 20, type = "Ljung-Box")

# ---- ARCH-LM test ----
ArchTest(as.numeric(ret), lags = 5)
ArchTest(as.numeric(ret), lags = 10)

# ---- GARCH(1,1) ----
spec_garch11 <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model     = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "norm"
)

fit_garch11 <- ugarchfit(spec = spec_garch11, data = ret)
fit_garch11

# ---- GJR-GARCH(1,1) ----
spec_gjr <- ugarchspec(
  variance.model = list(model = "gjrGARCH", garchOrder = c(1, 1)),
  mean.model     = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "norm"
)
fit_gjr <- ugarchfit(spec = spec_gjr, data = ret)
fit_gjr

# ---- EGARCH(1,1) ----
spec_egarch <- ugarchspec(
  variance.model = list(model = "eGARCH", garchOrder = c(1, 1)),
  mean.model     = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "norm"
)
fit_egarch <- ugarchfit(spec = spec_egarch, data = ret)
fit_egarch

# ---- Model comparison ----
aic_garch11  <- infocriteria(fit_garch11)[1]
bic_garch11  <- infocriteria(fit_garch11)[2]
aic_gjr     <- infocriteria(fit_gjr)[1]
bic_gjr     <- infocriteria(fit_gjr)[2]
aic_egarch  <- infocriteria(fit_egarch)[1]
bic_egarch  <- infocriteria(fit_egarch)[2]

model_comparison <- data.frame(
  Model = c("GARCH(1,1)", "GJR-GARCH(1,1)", "EGARCH(1,1)"),
  AIC   = c(aic_garch11, aic_gjr, aic_egarch),
  BIC   = c(bic_garch11, bic_gjr, bic_egarch)
)
model_comparison

# ---- Residual Diagnostics of the Selected EGARCH Model ----
z_egarch <- residuals(fit_egarch, standardize = TRUE)

Box.test(as.numeric(z_egarch), lag = 10, type = "Ljung-Box")

Box.test(as.numeric(z_egarch^2), lag = 10, type = "Ljung-Box")

ArchTest(as.numeric(z_egarch), lags = 10)

signbias(fit_egarch)

# ---- Volatility Forecasting ----
no <- length(ret_out)

mu_in <- mean(ret_in)
rdem  <- as.numeric(ret - mu_in)
eo    <- as.numeric(ret_out - mu_in)

fit_egarch_oos <- ugarchfit(
  data = rdem,
  spec = spec_egarch,
  out.sample = no
)

fc_egarch_oos <- ugarchforecast(
  fit_egarch_oos,
  n.roll = no - 1,
  n.ahead = 1
)

h_hat <- as.numeric(fc_egarch_oos@forecast$sigmaFor)^2

h_hat <- pmax(h_hat, 1e-8)

# ---- Plot volatility forecast ----
proxy <- eo^2

plot(proxy, type = "l",
     main = "Squared Returns vs Forecasted Variance (EGARCH)",
     xlab = "Out-of-sample time", ylab = "Value")
lines(h_hat, col = "red", lwd = 2)

legend("topright",
       legend = c("Squared returns (proxy)", "Forecasted variance"),
       col = c("black", "red"),
       lty = 1, bty = "n")

# ---- Forecast Evaluation ----
RMSE_vol  <- sqrt(mean((proxy - h_hat)^2))
QLIKE_vol <- mean(log(h_hat) + proxy / h_hat)

data.frame(RMSE_vol = RMSE_vol, QLIKE_vol = QLIKE_vol)

