# ================================================================
# DATA SCIENCE LAB - R PROGRAMMING
# QUESTION 2: EXPLORATORY DATA ANALYSIS AND DATA VISUALIZATION
#
# AIM:
# Perform univariate and multivariate exploration on a
# multidimensional dataset using plots and correlation analysis.
#
# DATASET: Iris
# ================================================================

# STEP 1: Install and load required packages.
packages <- c("ggplot2", "GGally", "andrews")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}
library(ggplot2)
library(GGally)
library(andrews)

# STEP 2: Load the built-in Iris dataset.
data(iris)

# STEP 3: Display the first six records, structure and summary.
head(iris)
str(iris)
dim(iris)
summary(iris)

# STEP 4: Select the four numeric columns.
iris_numeric <- iris[, 1:4]

# STEP 5: Create a histogram of Sepal Length.
ggplot(iris, aes(x = Sepal.Length)) +
  geom_histogram(bins = 20, fill = "skyblue", color = "black") +
  labs(title = "Histogram of Sepal Length",
       x = "Sepal Length", y = "Frequency")

# STEP 6: Create a box plot of Sepal Length by Species.
ggplot(iris, aes(x = Species, y = Sepal.Length, fill = Species)) +
  geom_boxplot() +
  labs(title = "Box Plot of Sepal Length by Species")

# STEP 7: Create a density plot of Sepal Length.
ggplot(iris, aes(x = Sepal.Length, fill = Species)) +
  geom_density(alpha = 0.4) +
  labs(title = "Density Plot of Sepal Length")

# STEP 8: Create a scatter plot.
ggplot(iris, aes(x = Sepal.Length, y = Petal.Length,
                 color = Species)) +
  geom_point(size = 3) +
  labs(title = "Sepal Length vs Petal Length")

# STEP 9: Create a scatter plot matrix for numeric variables.
GGally::ggpairs(iris, columns = 1:4,
                aes(color = Species, alpha = 0.6))

# STEP 10: Create a bubble chart.
# Bubble size represents Petal Length.
ggplot(iris, aes(x = Sepal.Length, y = Sepal.Width,
                 size = Petal.Length, color = Species)) +
  geom_point(alpha = 0.7) +
  labs(title = "Bubble Chart of Iris Dataset",
       size = "Petal Length")

# STEP 11: Create a parallel coordinate plot.
GGally::ggparcoord(
  data = iris,
  columns = 1:4,
  groupColumn = 5,
  scale = "uniminmax"
) +
  labs(title = "Parallel Coordinate Plot")

# STEP 12: Create Andrews curves for the numeric variables.
andrews_data <- andrews::andrews(
  iris_numeric,
  clr = as.factor(iris$Species)
)
plot(andrews_data, main = "Andrews Curves of Iris Dataset")

# STEP 13: Calculate and display the correlation matrix.
correlation_matrix <- cor(iris_numeric)
print(correlation_matrix)

# STEP 14: Visualize the correlation matrix.
GGally::ggcorr(iris_numeric, label = TRUE)

# RESULT:
# Univariate and multivariate analysis was performed on the Iris
# dataset. Histograms, box plots, density plots, scatter plots,
# bubble charts, parallel coordinate plots and Andrews curves
# were generated. Correlations between numeric variables were
# calculated and visualized.
