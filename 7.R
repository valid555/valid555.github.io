# ============================================================
# Practical 7: OLS, Homoscedasticity & Non-Linearity (mtcars)
# ============================================================

# 1. Load built-in car dataset
data(mtcars)
head(mtcars)

# 2. Fit OLS Linear Regression (predict mpg using wt and hp)
model_ols <- lm(mpg ~ wt + hp, data = mtcars)
summary(model_ols)

# 3. Check Linearity & Homoscedasticity visually
# Flat red line = Linear | Curved red line = Non-linear
# Even dot spread = Homoscedastic | Funnel shape = Heteroscedastic
plot(model_ols, which = 1)

# 4. Formal Homoscedasticity Test (Breusch-Pagan Test)
# Run install.packages("lmtest") once if not installed
library(lmtest)
bptest(model_ols)
# Rule: p-value > 0.05 = Homoscedastic (Good)
#       p-value < 0.05 = Heteroscedastic (Problem)

# 5. Fix Non-Linearity / Uneven Spread (Two Common Fixes)
# Fix A: Log transformation on Y
model_log <- lm(log(mpg) ~ wt + hp, data = mtcars)
summary(model_log)
plot(model_log, which = 1)

# Fix B: Add a squared term for curved relationship
model_quad <- lm(mpg ~ wt + I(wt^2) + hp, data = mtcars)
summary(model_quad)
plot(model_quad, which = 1)
bptest(model_quad)
