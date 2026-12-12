# ================================================================
# DATA SCIENCE LAB - R PROGRAMMING
# QUESTION 4: LOGISTIC REGRESSION AND MODEL EVALUATION
#
# AIM:
# Develop a logistic regression model to estimate the probability
# of student admission using GRE score, GPA and institutional rank.
#
# DATASET: UCLA Binary Admission
# ================================================================

# STEP 1: Install and load required packages.
packages <- c("caret", "ResourceSelection", "pROC")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}
library(caret)
library(ResourceSelection)
library(pROC)

# STEP 2: Import the UCLA binary admission dataset from web storage.
url <- "https://stats.idre.ucla.edu/stat/data/binary.csv"
admission <- read.csv(url)

# STEP 3: Display the first six records, structure and summary.
head(admission)
str(admission)
dim(admission)
summary(admission)

# STEP 4: Check missing values.
colSums(is.na(admission))

# STEP 5: Remove rows with missing values, if any.
admission <- na.omit(admission)

# STEP 6: Convert the admission outcome into a factor.
admission$admit <- factor(admission$admit, levels = c(0, 1))

# STEP 7: Divide data into training (80%) and testing (20%).
set.seed(123)
index <- createDataPartition(admission$admit, p = 0.80,
                             list = FALSE)
train_data <- admission[index, ]
test_data <- admission[-index, ]

# STEP 8: Build the logistic regression model.
model <- glm(admit ~ gre + gpa + rank,
             data = train_data,
             family = binomial)

# STEP 9: Display estimated coefficients and statistical significance.
summary(model)

# STEP 10: Calculate odds ratios by exponentiating coefficients.
odds_ratios <- exp(coef(model))
print(odds_ratios)

# STEP 11: Perform the Likelihood Ratio Test.
null_model <- glm(admit ~ 1, data = train_data,
                  family = binomial)
anova(null_model, model, test = "Chisq")

# STEP 12: Perform the Hosmer-Lemeshow goodness-of-fit test.
train_prob <- predict(model, type = "response")
ResourceSelection::hoslem.test(
  as.numeric(as.character(train_data$admit)),
  train_prob,
  g = 10
)

# STEP 13: Predict admission probabilities for the test data.
test_prob <- predict(model, newdata = test_data,
                     type = "response")

# STEP 14: Convert probabilities into predicted classes.
predicted_class <- ifelse(test_prob >= 0.5, 1, 0)
predicted_class <- factor(predicted_class, levels = c(0, 1))

# STEP 15: Generate the confusion matrix and classification metrics.
confusionMatrix(predicted_class, test_data$admit,
                positive = "1")

# STEP 16: Generate ROC curve and calculate AUC.
roc_result <- pROC::roc(
  response = test_data$admit,
  predictor = test_prob,
  levels = c("0", "1"),
  direction = "<"
)
plot(roc_result, main = "ROC Curve - Logistic Regression")
pROC::auc(roc_result)

# RESULT:
# Logistic regression was used to estimate student admission
# probabilities. Coefficients, odds ratios and significance were
# examined. Likelihood Ratio and Hosmer-Lemeshow tests were used
# for goodness of fit. Confusion matrix, accuracy, precision,
# recall, ROC curve and AUC were used for evaluation.
