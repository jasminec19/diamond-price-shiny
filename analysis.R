diamonds <- read.csv("diamonds_clean.csv")

# Treat cut, color, and clarity as categories
diamonds$cut <- factor(diamonds$cut)
diamonds$color <- factor(diamonds$color)
diamonds$clarity <- factor(diamonds$clarity)

# Use 80% to train the models and 20% to check their predictions
set.seed(42)
train_rows <- sample.int(nrow(diamonds), floor(0.8 * nrow(diamonds)))
train <- diamonds[train_rows, ]
validation <- diamonds[-train_rows, ]

# Fit both models using the same training data
carat_model <- lm(price ~ carat, data = train)
quality_model <- lm(price ~ carat + cut + color + clarity, data = train)

# Predict prices for the same validation diamonds
carat_predictions <- predict(carat_model, newdata = validation)
quality_predictions <- predict(quality_model, newdata = validation)

rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2))
}

round(c(
  carat_only = rmse(validation$price, carat_predictions),
  carat_and_quality = rmse(validation$price, quality_predictions)
))