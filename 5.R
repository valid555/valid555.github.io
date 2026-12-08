# Autocorrelation
library(lmtest)
library(sandwich)
library(nlme)

# 1. Load EuStockMarkets dataset
data(EuStockMarkets)
dax <- as.numeric(EuStockMarkets[, "DAX"])
time_index <- seq_along(dax)
dax_data <- data.frame(dax = dax, time = time_index)

# 2. Fit linear time-trend regression and plot
ts_model <- lm(dax ~ time, data = dax_data)
summary(ts_model)

plot(dax, type = "l",
     xlab = "Observation",
     ylab = "DAX index",
     main = "DAX Stock Market Index")

plot(resid(ts_model), type = "l",
     xlab = "Observation",
     ylab = "Residuals",
     main = "Regression Residuals over Time")
abline(h = 0, lty = 2, col = "red")

# 3. Detection Method 1: Durbin-Watson test
dw_test <- dwtest(ts_model)
print(dw_test)

if (dw_test$p.value < 0.05) {
  cat("Decision: Reject H0. There is evidence of positive first-order autocorrelation.\n")
} else {
  cat("Decision: Fail to reject H0. There is insufficient evidence for positive first-order autocorrelation.\n")
}

# 4. Detection Method 2: Breusch-Godfrey tests (Lag 1 and Lag 4)
bg_test_1 <- bgtest(ts_model, order = 1)
bg_test_4 <- bgtest(ts_model, order = 4)
print(bg_test_1)
print(bg_test_4)

# 5. Detection Method 3: ACF and PACF of residuals
acf(resid(ts_model), main = "ACF of Linear-Trend Regression Residuals")
pacf(resid(ts_model), main = "PACF of Linear-Trend Regression Residuals")

# 6. Remedy 1: Newey-West robust standard errors
coeftest(ts_model)
coeftest(ts_model, vcov. = NeweyWest(ts_model, lag = 5, prewhite = FALSE, adjust = TRUE))

# 7. Remedy 2: Quadratic trend model
ts_model2 <- lm(dax ~ time + I(time^2), data = dax_data)
summary(ts_model2)

par(mfrow = c(2, 2))
plot(ts_model, which = 1)
plot(ts_model2, which = 1)
plot(ts_model, which = 2)
plot(ts_model2, which = 2)
par(mfrow = c(1, 1))

bgtest(ts_model2, order = 1)

# 8. Remedy 3: Generalized Least Squares (GLS) with AR(1) errors
gls_model <- gls(dax ~ time, data = dax_data, correlation = corAR1(form = ~ time), method = "REML")
summary(gls_model)

gls_resid <- resid(gls_model, type = "normalized")
plot(gls_resid, type = "l",
     xlab = "Observation",
     ylab = "Normalised residuals",
     main = "GLS Residuals with AR(1) Errors")
abline(h = 0, lty = 2, col = "red")

acf(gls_resid, main = "ACF of GLS Normalised Residuals")

# 9. Remedy 4: First differencing
dax_diff <- diff(dax)
plot(dax_diff, type = "l",
     xlab = "Observation",
     ylab = "Change in DAX index",
     main = "First Differences of DAX")

diff_model <- lm(dax_diff ~ 1)
summary(diff_model)
bgtest(diff_model, order = 1)
acf(resid(diff_model), main = "ACF of Differenced-Series Residuals")
