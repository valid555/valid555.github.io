# Interpreting Dummy Variables

# Example 1: Single Dummy Variable (mtcars)
data("mtcars")
mtcars$am <- factor(mtcars$am, levels = c(0, 1), labels = c("Automatic", "Manual"))

model1 <- lm(mpg ~ am, data = mtcars)
summary(model1)

# Example 2: Multiple Dummy Variables (iris)
data("iris")
iris$Species <- factor(iris$Species)

model2 <- lm(Sepal.Length ~ Species + Sepal.Width + Petal.Length, data = iris)
summary(model2)
