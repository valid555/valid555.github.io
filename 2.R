# Multiple Linear Regression Model
library(car)

# 1. Create the dataset
house <- data.frame(
  Area = c(1200, 1500, 1800, 2000, 1100,
           1600, 2200, 1400, 1900, 2500,
           1300, 1700, 2100, 1550, 2300),
  Bedrooms = c(2, 3, 3, 4, 2,
               3, 4, 2, 4, 5,
               2, 3, 4, 3, 4),
  Age = c(10, 8, 5, 6, 15,
          12, 4, 7, 9, 3,
          14, 6, 5, 10, 2),
  Price = c(52, 68, 82, 95, 48,
            65, 108, 61, 88, 125,
            55, 78, 101, 67, 115)
)
print(house)

# 2. Explore the dataset
str(house)
summary(house)
head(house)
dim(house)

# 3. Scatter plots
plot(house$Area, house$Price,
     main = "Area vs House Price",
     xlab = "Area (sq.ft.)",
     ylab = "Price (Lakhs)",
     pch = 19)

plot(house$Bedrooms, house$Price,
     main = "Bedrooms vs House Price",
     xlab = "Number of Bedrooms",
     ylab = "Price (Lakhs)",
     pch = 19)

plot(house$Age, house$Price,
     main = "Age vs House Price",
     xlab = "House Age (years)",
     ylab = "Price (Lakhs)",
     pch = 19)

# 4. Correlation analysis
cor(house)

# 5. Fit multiple linear regression model
model <- lm(Price ~ Area + Bedrooms + Age, data = house)
model
summary(model)

# 6. Regression coefficients and fitted equation
coefficients <- coef(model)
print(coefficients)

cat("\nFitted regression equation:\n")
cat(sprintf("Price = %.4f + (%.4f * Area) + (%.4f * Bedrooms) + (%.4f * Age)\n",
            coefficients[1], coefficients[2],
            coefficients[3], coefficients[4]))

# 7. Test individual regression coefficients
coefficient_tests <- summary(model)$coefficients
print(coefficient_tests)

alpha <- 0.05

area_p_value <- coefficient_tests["Area", "Pr(>|t|)"]
cat("\nArea p-value:", area_p_value, "\n")
if (area_p_value < alpha) {
  cat("Area is statistically significant at the 5% level.\n")
} else {
  cat("Area is not statistically significant at the 5% level.\n")
}

age_p_value <- coefficient_tests["Age", "Pr(>|t|)"]
cat("\nAge p-value:", age_p_value, "\n")
if (age_p_value < alpha) {
  cat("Age is statistically significant at the 5% level, holding the other predictors constant.\n")
} else {
  cat("Age is not statistically significant at the 5% level, holding the other predictors constant.\n")
}

# 8. Confidence intervals
confint(model, level = 0.95)

# 9. R-squared and Adjusted R-squared
r_squared <- summary(model)$r.squared
adjusted_r_squared <- summary(model)$adj.r.squared
cat("\nR-squared:", r_squared, "\n")
cat("Adjusted R-squared:", adjusted_r_squared, "\n")

# 10. Overall significance
summary(model)

# 11. Prediction (Area = 1850, Bedrooms = 3, Age = 7)
new_house <- data.frame(Area = 1850, Bedrooms = 3, Age = 7)
predict(model, newdata = new_house)
predict(model, newdata = new_house, interval = "confidence", level = 0.95)
predict(model, newdata = new_house, interval = "prediction", level = 0.95)

# 12. Prediction (Area = 2000, Bedrooms = 4, Age = 8)
question5_house <- data.frame(Area = 2000, Bedrooms = 4, Age = 8)
predict(model, newdata = question5_house)
predict(model, newdata = question5_house, interval = "confidence", level = 0.95)
predict(model, newdata = question5_house, interval = "prediction", level = 0.95)

# 13. Diagnostic plots
par(mfrow = c(2, 2))
plot(model)
par(mfrow = c(1, 1))

# 14. Residual analysis
residuals(model)
fitted(model)

plot(fitted(model), residuals(model),
     xlab = "Fitted Values",
     ylab = "Residuals",
     main = "Residuals vs Fitted Values",
     pch = 19)
abline(h = 0, lty = 2)

# 15. Normality of residuals
hist(residuals(model),
     main = "Histogram of Residuals",
     xlab = "Residuals")

qqnorm(residuals(model), main = "Normal Q-Q Plot")
qqline(residuals(model))

# 16. Multicollinearity check using VIF
vif(model)

# 17. Compare full model with reduced model
model_reduced <- lm(Price ~ Area + Age, data = house)
summary(model_reduced)
anova(model_reduced, model)
