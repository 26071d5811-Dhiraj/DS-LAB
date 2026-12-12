# ================================================================
# DATA SCIENCE LAB - R PROGRAMMING
# QUESTION 3: SIMPLE AND MULTIPLE LINEAR REGRESSION
#
# AIM:
# To develop simple and multiple linear regression models
# to predict house prices using different house attributes.
#
# DATASET: Housing Price Dataset
# ================================================================

# STEP 1: Install and load the required package.
if (!requireNamespace("caret", quietly = TRUE)) {
  install.packages("caret")
}
library(caret)

# STEP 2: Import the Housing Price dataset from web storage.
url <- "https://raw.githubusercontent.com/shahndaa/Housing-prices/main/Housing.csv"
housing <- read.csv(url, stringsAsFactors = TRUE)

# Display the first six records.
head(housing)

# STEP 3: Display dataset structure, dimensions and summary.
str(housing)
dim(housing)
summary(housing)

# STEP 4: Identify and handle missing values.
colSums(is.na(housing))
housing <- na.omit(housing)

# STEP 5: Divide the dataset into training and testing sets.
# 80% is used for training and 20% for testing.
set.seed(123)
index <- createDataPartition(
  housing$price,
  p = 0.80,
  list = FALSE
)
train_data <- housing[index, ]
test_data <- housing[-index, ]

# STEP 6: Develop Simple Linear Regression.
# This model predicts house price using area only.
simple_model <- lm(price ~ area, data = train_data)
summary(simple_model)

# STEP 7: Predict house prices using Simple Regression.
simple_pred <- predict(simple_model, newdata = test_data)
print(simple_pred)

# STEP 8: Develop Multiple Linear Regression.
# This model uses several house attributes.
multiple_model <- lm(
  price ~ area + bedrooms + bathrooms + stories +
    parking + mainroad + guestroom + basement +
    hotwaterheating + airconditioning + prefarea +
    furnishingstatus,
  data = train_data
)
summary(multiple_model)

# STEP 9: Predict house prices using Multiple Regression.
multiple_pred <- predict(multiple_model, newdata = test_data)
print(multiple_pred)

# STEP 10: Define a function to calculate evaluation metrics.
calculate_metrics <- function(actual, predicted) {
  r2 <- 1 - sum((actual - predicted)^2) /
    sum((actual - mean(actual))^2)

  mae <- mean(abs(actual - predicted))
  rmse <- sqrt(mean((actual - predicted)^2))

  return(c(
    R_squared = r2,
    MAE = mae,
    RMSE = rmse
  ))
}

# STEP 11: Evaluate Simple Linear Regression.
simple_results <- calculate_metrics(test_data$price, simple_pred)
print(simple_results)

# STEP 12: Evaluate Multiple Linear Regression.
multiple_results <- calculate_metrics(test_data$price, multiple_pred)
print(multiple_results)

# STEP 13: Display Adjusted R-squared for both models.
summary(simple_model)$adj.r.squared
summary(multiple_model)$adj.r.squared

# STEP 14: Perform residual analysis for the Multiple Regression model.
residual_values <- residuals(multiple_model)
fitted_values <- fitted(multiple_model)

# STEP 15: Plot residuals against fitted values.
plot(
  fitted_values,
  residual_values,
  main = "Residuals vs Fitted Values",
  xlab = "Fitted Values",
  ylab = "Residuals"
)
abline(h = 0, col = "red")

# STEP 16: Generate the Normal Q-Q plot.
qqnorm(residual_values, main = "Normal Q-Q Plot of Residuals")
qqline(residual_values, col = "red")

# STEP 17: Compare both regression models.
comparison <- rbind(
  Simple_Regression = simple_results,
  Multiple_Regression = multiple_results
)
print(comparison)

# STEP 18: Display Adjusted R-squared comparison.
cat(
  "Simple Regression Adjusted R-squared:",
  summary(simple_model)$adj.r.squared, "\n"
)
cat(
  "Multiple Regression Adjusted R-squared:",
  summary(multiple_model)$adj.r.squared, "\n"
)

# ================================================================
# RESULT:
# Simple and Multiple Linear Regression models were developed
# to predict house prices using the Housing Price dataset.
# The models were evaluated using R-squared, Adjusted R-squared,
# MAE and RMSE. Residual analysis was also performed.
# ================================================================
