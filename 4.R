# Multicollinearity
library(car)
library(glmnet)
library(pls)

# 1. Load dataset and fit base model
data(mtcars)
model <- lm(mpg ~ wt + hp, data = mtcars)

# 2. Detection Method 1: Correlation matrix and scatter plot
xvars <- mtcars[, c("wt", "hp")]
cor(xvars)

plot(mtcars$wt, mtcars$hp,
     xlab = "Weight (wt)",
     ylab = "Horsepower (hp)",
     main = "Vehicle Weight versus Horsepower",
     pch = 19)
abline(lm(hp ~ wt, data = mtcars), lwd = 2, col = "blue")

# 3. Detection Method 2: Variance Inflation Factor (VIF)
vif_values <- vif(model)
print(vif_values)

# 4. Detection Method 3: Tolerance (1 / VIF)
tolerance <- 1 / vif_values
print(tolerance)

# 5. Detection Method 4: Compare full and single-predictor models
model_both <- lm(mpg ~ wt + hp, data = mtcars)
model_wt <- lm(mpg ~ wt, data = mtcars)
model_hp <- lm(mpg ~ hp, data = mtcars)
summary(model_both)
summary(model_wt)
summary(model_hp)

# 6. Remedy 1: Reduced model (remove redundant predictor)
model_reduced <- lm(mpg ~ wt, data = mtcars)
summary(model_reduced)

# 7. Remedy 2: Ridge regression with cross-validation
X <- model.matrix(mpg ~ wt + hp, data = mtcars)[, -1, drop = FALSE]
y <- mtcars$mpg

set.seed(123)
cv_ridge <- cv.glmnet(X, y, alpha = 0, standardize = TRUE)
cv_ridge$lambda.min
coef(cv_ridge, s = "lambda.min")
plot(cv_ridge, main = "Cross-validation for Ridge Regression")

# 8. Remedy 3: Principal Component Regression (PCR)
set.seed(123)
pcr_model <- pcr(mpg ~ wt + hp, data = mtcars, scale = TRUE, validation = "CV")
summary(pcr_model)
RMSEP(pcr_model, estimate = "CV")
validationplot(pcr_model, val.type = "RMSEP")
