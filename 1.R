# Load required packages for the session
library(ggplot2)
library(lmtest)

# 1. Create and view the dataset
income <- c(20, 30, 40, 50, 60, 70, 80, 90, 100, 110)
consumption <- c(24, 31, 39, 43, 51, 57, 63, 71, 76, 84)
data <- data.frame(income, consumption)
print(data)
head(data)
str(data)

# 2. Descriptive statistics & Correlation
summary(data)
mean(data$income)
mean(data$consumption)
sd(data$income)
sd(data$consumption)
cor(data$income, data$consumption)

# 3. Scatter plot
plot(
  data$income,
  data$consumption,
  main = "Income and Consumption",
  xlab = "Income",
  ylab = "Consumption",
  pch = 19,
  col = "blue"
)

# 4. Estimate OLS regression & view results
model <- lm(consumption ~ income, data = data)
summary(model)
coef(model)

# 5. Add predicted values & residuals to dataset
data$predicted <- fitted(model)
data$residuals <- residuals(model)
print(data)

# 6. Plot OLS regression line (Base R)
plot(
  data$income,
  data$consumption,
  main = "OLS Regression Line",
  xlab = "Income",
  ylab = "Consumption",
  pch = 19,
  col = "blue"
)
abline(model, col = "red", lwd = 2)

# 7. Plot OLS regression line (ggplot2)
ggplot(data, aes(x = income, y = consumption)) +
  geom_point(color = "blue", size = 3) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(
    title = "Income and Consumption",
    x = "Income",
    y = "Consumption"
  ) +
  theme_minimal()

# 8. R-squared, Adjusted R-squared & Confidence Intervals
summary(model)$r.squared
summary(model)$adj.r.squared
confint(model)

# 9. Prediction for income = 120
new_data <- data.frame(income = 120)
predict(model, newdata = new_data)
predict(model, newdata = new_data, interval = "confidence")
predict(model, newdata = new_data, interval = "prediction")

# 10. Diagnostic Plots & Tests
plot(
  fitted(model),
  residuals(model),
  main = "Residuals vs Fitted Values",
  xlab = "Fitted Values",
  ylab = "Residuals",
  pch = 19,
  col = "blue"
)
abline(h = 0, col = "red", lwd = 2)

hist(
  residuals(model),
  main = "Histogram of Residuals",
  xlab = "Residuals",
  col = "lightblue"
)

qqnorm(residuals(model), main = "Normal Q-Q Plot")
qqline(residuals(model), col = "red", lwd = 2)

shapiro.test(residuals(model))
cooks.distance(model)
plot(model, which = 4)
bptest(model)
