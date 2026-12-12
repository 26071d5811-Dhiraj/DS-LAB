# ================================================================
# DATA SCIENCE LAB - R PROGRAMMING
# QUESTION 5: CLASSIFICATION USING k-NN, NAIVE BAYES AND DECISION TREE
#
# AIM:
# Implement k-Nearest Neighbors, Naive Bayes and Decision Tree
# algorithms, evaluate their performance and compare the models.
#
# DATASET: Iris
# ================================================================

# STEP 1: Install and load required packages.
packages <- c("class", "e1071", "rpart", "caret")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}
library(class)
library(e1071)
library(rpart)
library(caret)

# STEP 2: Load the Iris dataset.
data(iris)
data_set <- iris

# STEP 3: Display the first six records, structure and summary.
head(data_set)
str(data_set)
dim(data_set)
summary(data_set)

# STEP 4: Check for missing values.
colSums(is.na(data_set))

# STEP 5: Split the data into training (80%) and testing (20%).
set.seed(123)
index <- createDataPartition(data_set$Species, p = 0.80,
                             list = FALSE)
train_data <- data_set[index, ]
test_data <- data_set[-index, ]

# STEP 6: Prepare and standardize numeric variables for k-NN.
# Standardization is useful because k-NN uses distance calculations.
preprocess <- preProcess(train_data[, 1:4],
                         method = c("center", "scale"))
train_scaled <- predict(preprocess, train_data[, 1:4])
test_scaled <- predict(preprocess, test_data[, 1:4])

# STEP 7: Build the k-Nearest Neighbors model (k = 5).
knn_pred <- class::knn(
  train = train_scaled,
  test = test_scaled,
  cl = train_data$Species,
  k = 5
)

# STEP 8: Evaluate the k-NN model.
knn_result <- confusionMatrix(knn_pred, test_data$Species)
print(knn_result)

# STEP 9: Build the Naive Bayes model.
naive_model <- e1071::naiveBayes(
  Species ~ .,
  data = train_data
)

# STEP 10: Predict using Naive Bayes.
naive_pred <- predict(naive_model, newdata = test_data)

# STEP 11: Evaluate the Naive Bayes model.
naive_result <- confusionMatrix(naive_pred, test_data$Species)
print(naive_result)

# STEP 12: Build the Decision Tree model.
tree_model <- rpart::rpart(
  Species ~ .,
  data = train_data,
  method = "class"
)

# STEP 13: Display the Decision Tree.
plot(tree_model, uniform = TRUE,
     main = "Decision Tree - Iris Dataset")
text(tree_model, use.n = TRUE, cex = 0.7)

# STEP 14: Predict using the Decision Tree.
tree_pred <- predict(tree_model, newdata = test_data,
                     type = "class")

# STEP 15: Evaluate the Decision Tree model.
tree_result <- confusionMatrix(tree_pred, test_data$Species)
print(tree_result)

# STEP 16: Compare the accuracy of all three models.
comparison <- data.frame(
  Model = c("k-NN", "Naive Bayes", "Decision Tree"),
  Accuracy = c(
    as.numeric(knn_result$overall["Accuracy"]),
    as.numeric(naive_result$overall["Accuracy"]),
    as.numeric(tree_result$overall["Accuracy"])
  )
)
print(comparison)

# STEP 17: Identify the model with the highest accuracy.
best_model <- comparison$Model[which.max(comparison$Accuracy)]
cat("Best model based on accuracy:", best_model, "\n")

# RESULT:
# k-NN, Naive Bayes and Decision Tree models were developed
# using the Iris dataset. Their classification performance
# was evaluated and compared using confusion matrices and
# accuracy. The model with the highest test accuracy was identified.
