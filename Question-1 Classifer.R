# Install necessary packages if not already installed
install.packages(c("readr", "ggplot2", "dplyr", "corrplot", "caret", "e1071", "class", "rpart", "rpart.plot"))
# Load the libraries
library(readr)
library(ggplot2)
library(dplyr)
library(corrplot)
library(caret)
library(e1071)
library(class)
library(rpart)
library(rpart.plot)
# Load the dataset
data <- read_csv("C:/Users/vaish/Downloads/Bank_Personal_Loan_Modelling.csv")
# Split data into training and testing sets
set.seed(123)
train_index <- createDataPartition(data$PersonalLoan, p = 0.7, list = FALSE)
train_data <- data[train_index, ]
test_data <- data[-train_index, ]
# Check the column names to ensure they are correct
print(colnames(data))
# Convert 'Personal Loan' to a factor
data$PersonalLoan <- as.factor(data$`Personal Loan`)
# Verify the conversion and check distinct levels
print(levels(data$PersonalLoan))
print(table(data$PersonalLoan))
# Split data into training and testing sets
set.seed(123)
train_index <- createDataPartition(data$PersonalLoan, p = 0.7, list = FALSE)
train_data <- data[train_index, ]
test_data <- data[-train_index, ]
# Verify the split
print(dim(train_data))
print(dim(test_data))

# Train a Decision Tree model
tree_model <- rpart(PersonalLoan ~ ., data = train_data, method = "class")
rpart.plot(tree_model)

# Predict on the test set
tree_predictions <- predict(tree_model, test_data, type = "class")

# Confusion matrix for Decision Tree
confusion_matrix_tree <- confusionMatrix(tree_predictions, test_data$PersonalLoan)
print(confusion_matrix_tree)

# Normalize the numeric data
normalize <- function(x) {
  return ((x - min(x)) / (max(x) - min(x)))
}

numeric_columns <- c("Age", "Experience", "Income", "CCAvg", "Mortgage")
normalized_data <- as.data.frame(lapply(data[, numeric_columns], normalize))
normalized_data$PersonalLoan <- data$PersonalLoan

# Split normalized data into training and testing sets
train_data <- normalized_data[train_index, ]
test_data <- normalized_data[-train_index, ]

# Train a K-NN model
knn_model <- knn(train = train_data[, -6], test = test_data[, -6], cl = train_data$PersonalLoan, k = 5)

# Confusion matrix for K-NN
confusion_matrix_knn <- confusionMatrix(knn_model, test_data$PersonalLoan)
print(confusion_matrix_knn)