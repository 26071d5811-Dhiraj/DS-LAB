# ================================================================
# DATA SCIENCE LAB - R PROGRAMMING
# QUESTION 1: DATA IMPORT, PREPROCESSING AND DESCRIPTIVE STATISTICS
#
# AIM:
# Import a dataset from web storage, examine its structure,
# handle missing values and duplicates, calculate descriptive
# statistics, and identify/handle outliers using the IQR method.
#
# DATASET: Titanic
# ================================================================

# STEP 1: Install and load the required packages.
# Run install.packages() only once if the package is not installed.
if (!requireNamespace("moments", quietly = TRUE)) {
  install.packages("moments")
}
library(moments)

# STEP 2: Import the Titanic dataset from web storage.
url <- "https://raw.githubusercontent.com/datasciencedojo/datasets/master/titanic.csv"
data <- read.csv(url, stringsAsFactors = FALSE)

# STEP 3: Display the first six records.
head(data)

# STEP 4: Display the structure, dimensions and summary.
str(data)
dim(data)
summary(data)

# STEP 5: Identify missing values in every column.
colSums(is.na(data))

# STEP 6: Define a function to find the most frequent value (mode).
get_mode <- function(x) {
  x <- x[!is.na(x) & x != ""]
  values <- unique(x)
  values[which.max(tabulate(match(x, values)))]
}

# STEP 7: Handle missing values.
# Replace missing Age values with the median Age.
data$Age[is.na(data$Age)] <- median(data$Age, na.rm = TRUE)

# Replace missing Embarked values with the most frequent value.
data$Embarked[is.na(data$Embarked) | data$Embarked == ""] <-
  get_mode(data$Embarked)

# Replace missing Cabin values with the label "Unknown".
data$Cabin[is.na(data$Cabin) | data$Cabin == ""] <- "Unknown"

# Check missing values after handling.
colSums(is.na(data))

# STEP 8: Identify and remove duplicate records.
sum(duplicated(data))
data <- data[!duplicated(data), ]

# STEP 9: Select the Age column for descriptive statistics.
x <- data$Age
x <- x[!is.na(x)]

# STEP 10: Calculate mean, median and mode.
mean(x)
median(x)
get_mode(x)

# STEP 11: Calculate variance and standard deviation.
var(x)
sd(x)

# STEP 12: Calculate skewness and kurtosis.
skewness(x)
kurtosis(x)

# STEP 13: Calculate Q1, Q3 and Interquartile Range.
Q1 <- quantile(x, 0.25)
Q3 <- quantile(x, 0.75)
IQR_value <- IQR(x)

# STEP 14: Calculate the lower and upper outlier limits.
lower_limit <- Q1 - 1.5 * IQR_value
upper_limit <- Q3 + 1.5 * IQR_value

lower_limit
upper_limit

# STEP 15: Identify and display outliers.
outliers <- x[x < lower_limit | x > upper_limit]
print(outliers)

# STEP 16: Handle outliers by removing rows outside the Age limits.
clean_data <- data[
  data$Age >= lower_limit & data$Age <= upper_limit, ]

# Display the cleaned data and its dimensions.
head(clean_data)
dim(clean_data)

# RESULT:
# The Titanic dataset was imported and explored. Missing values
# were handled, duplicate records were removed, descriptive
# statistics were calculated, and Age outliers were identified
# and removed using the IQR method.
