# Heteroscedasticity
library(lmtest)
library(sandwich)

# 1. Load and inspect mtcars dataset
data(mtcars)
head(mtcars)
str(mtcars)
summary(mtcars)

# 2. Fit OLS regression model
model <- lm(mpg ~ wt + hp, data = mtcars)
summary(model)

# 3. Detection Method 1: Residual vs Fitted plots
plot(fitted(model), resid(model),
     xlab = "Fitted values",
     ylab = "Residuals",
     main = "Residuals versus Fitted Values",
     pch = 19)
abline(h = 0, lty = 2, col = "red")

plot(model, which = 1)

# 4. Detection Method 2: Breusch-Pagan test
bp_test <- bptest(model)
print(bp_test)

if (bp_test$p.value < 0.05) {
  cat("Decision: Reject H0. There is evidence of heteroscedasticity at 5%.\n")
} else {
  cat("Decision: Fail to reject H0. There is insufficient evidence of heteroscedasticity at 5%.\n")
}

# 5. Detection Method 3: White-type auxiliary regression test
white_model <- lm(I(resid(model)^2) ~ wt + hp + I(wt^2) + I(hp^2) + wt:hp, data = mtcars)
n <- nobs(model)
LM_white <- n * summary(white_model)$r.squared
p_white <- pchisq(LM_white, df = 5, lower.tail = FALSE)
cat("LM statistic =", LM_white, "\n")
cat("p-value =", p_white, "\n")

if (p_white < 0.05) {
  cat("Decision: Reject H0. The auxiliary regression indicates evidence of heteroscedasticity.\n")
} else {
  cat("Decision: Fail to reject H0. There is insufficient evidence from this White-type test.\n")
}

# 6. Remedy 1: HC3 robust standard errors
coeftest(model)
coeftest(model, vcov. = vcovHC(model, type = "HC3"))

# 7. Remedy 2: Log transformation of response variable
model_log <- lm(log(mpg) ~ wt + hp, data = mtcars)
summary(model_log)
plot(model_log, which = 1)
bptest(model_log)

# 8. Remedy 3: Weighted Least Squares (WLS)
model_wls <- lm(mpg ~ wt + hp, data = mtcars, weights = 1 / wt^2)
summary(model_wls)
plot(model_wls, which = 1)
bptest(model_wls)
