# MINI PROJECT: Predicting Housing Prices (Linear Regression Only)

packages <- c("MASS", "ggplot2", "caret")

for (p in packages) {
  if (!require(p, character.only = TRUE))
    install.packages(p)
  library(p, character.only = TRUE)
}

# Load Dataset
data("Boston")

head(Boston)
summary(Boston)
sum(is.na(Boston))

# Visualization
ggplot(Boston, aes(x = rm, y = medv)) +
  geom_point(color = "blue") +
  geom_smooth(method = "lm", color = "red") +
  ggtitle("Relationship between Rooms and Housing Price") +
  xlab("Average Number of Rooms") +
  ylab("Median Value of Home ($1000s)")

# Train-Test Split
set.seed(123)

train_index <- createDataPartition(
  Boston$medv,
  p = 0.8,
  list = FALSE
)

train_data <- Boston[train_index, ]
test_data  <- Boston[-train_index, ]

# Model Training
model <- lm(medv ~ ., data = train_data)

summary(model)

# Prediction
predictions <- predict(model, newdata = test_data)

# Evaluation
rmse <- sqrt(mean((test_data$medv - predictions)^2))
r2 <- cor(test_data$medv, predictions)^2

cat("Model Evaluation:\n")
cat("RMSE =", round(rmse, 2), "\n")
cat("R-squared =", round(r2, 3), "\n")

# Visualization
plot(
  test_data$medv,
  predictions,
  col = "darkgreen",
  pch = 16,
  xlab = "Actual Prices",
  ylab = "Predicted Prices",
  main = "Actual vs Predicted Housing Prices"
)

abline(0, 1, col = "red", lwd = 2)

cat("\nConclusion:\n")
cat("Linear Regression model successfully predicts housing prices.\n")
cat("RMSE shows the average prediction error.\n")
cat("R-squared shows how well the model fits the data.\n")
cat("Higher R-squared and lower RMSE mean better performance.\n")