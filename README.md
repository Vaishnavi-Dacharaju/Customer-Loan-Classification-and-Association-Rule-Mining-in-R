# Customer-Loan-Classification-and-Association-Rule-Mining-in-R
Hands-on R analytics project involving data exploration, supervised classification using Decision Tree and K-NN algorithms, and association rule analysis to identify key factors driving personal loan decisions.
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

# Install necessary packages if not already installed
install.packages("arules")
install.packages("arulesViz")
# Load the libraries
library(readr)
library(arules)
library(arulesViz)
# Load the dataset
data <- read_csv("/mnt/data/Bank_Personal_Loan_Modelling.csv")
# Load the dataset
data <- read_csv("C:/Users/vaish/Downloads/Bank_Personal_Loan_Modelling.csv")

# Convert necessary columns to factors for association rule mining
data$`Personal Loan` <- as.factor(data$`Personal Loan`)
data$`Securities Account` <- as.factor(data$`Securities Account`)
data$`CD Account` <- as.factor(data$`CD Account`)
data$Online <- as.factor(data$Online)
data$CreditCard <- as.factor(data$CreditCard)

# Check the structure of the data
str(data)

# Convert the data frame to transactions
trans <- as(data, "transactions")

# Apply the Apriori algorithm
rules <- apriori(trans, parameter = list(supp = 0.01, conf = 0.8))

# Sort rules by lift and inspect the top 25 rules
sorted_rules <- sort(rules, by = "lift", decreasing = TRUE)
top25_rules <- sorted_rules[1:25]
inspect(top25_rules)

# Extract and describe the top 5 interesting rules
top5_rules <- head(top25_rules, 5)
inspect(top5_rules)

# Plot the top 5 rules
plot(top5_rules, method = "graph", engine = "htmlwidget")

# Pruning rules with high confidence
high_confidence_rules <- subset(rules, confidence > 0.9)

# Pruning redundant rules
subset_matrix <- is.subset(high_confidence_rules, high_confidence_rules)
subset_matrix[lower.tri(subset_matrix, diag = TRUE)] <- NA
redundant <- colSums(subset_matrix, na.rm = TRUE) >= 1
pruned_rules <- high_confidence_rules[!redundant]

# Inspect pruned rules
inspect(pruned_rules)

# Plot the pruned rules
plot(pruned_rules, method = "graph", engine = "htmlwidget")

# Plot a matrix-based visualization
plot(pruned_rules, method = "matrix", measure = "lift")

# Plot a grouped matrix plot
plot(pruned_rules, method = "grouped")

# Install necessary packages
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
# Boxplot for four attributes
ggplot(data, aes(x = as.factor(PersonalLoan), y = Age)) + 
  geom_boxplot() + 
  labs(title = "Boxplot of Age vs Personal Loan", x = "Personal Loan", y = "Age")
# Convert 'Personal Loan' to a factor
data$PersonalLoan <- as.factor(data$`Personal Loan`)
# Boxplot for four attributes
ggplot(data, aes(x = PersonalLoan, y = Age)) + 
  geom_boxplot() + 
  labs(title = "Boxplot of Age vs Personal Loan", x = "Personal Loan", y = "Age")
ggplot(data, aes(x = PersonalLoan, y = Income)) + 
  geom_boxplot() + 
  labs(title = "Boxplot of Income vs Personal Loan", x = "Personal Loan", y = "Income")

ggplot(data, aes(x = PersonalLoan, y = CCAvg)) + 
  geom_boxplot() + 
  labs(title = "Boxplot of CCAvg vs Personal Loan", x = "Personal Loan", y = "CCAvg")

# Histograms for four attributes
ggplot(data, aes(x = Age)) + 
  geom_histogram(binwidth = 5, fill = "blue", color = "black") + 
  labs(title = "Histogram of Age", x = "Age", y = "Frequency")

ggplot(data, aes(x = Income)) + 
  geom_histogram(binwidth = 10, fill = "green", color = "black") + 
  labs(title = "Histogram of Income", x = "Income", y = "Frequency")

ggplot(data, aes(x = Experience)) + 
  geom_histogram(binwidth = 5, fill = "purple", color = "black") + 
  labs(title = "Histogram of Experience", x = "Experience", y = "Frequency")

ggplot(data, aes(x = CCAvg)) + 
  geom_histogram(binwidth = 1, fill = "orange", color = "black") + 
  labs(title = "Histogram of CCAvg", x = "CCAvg", y = "Frequency")

# Bar charts for categorical variables
ggplot(data, aes(x = as.factor(Education))) + 
  geom_bar(fill = "blue") + 
  labs(title = "Bar Chart of Education", x = "Education", y = "Count")

ggplot(data, aes(x = as.factor(`Securities Account`))) + 
  geom_bar(fill = "green") + 
  labs(title = "Bar Chart of Securities Account", x = "Securities Account", y = "Count")

ggplot(data, aes(x = as.factor(`CD Account`))) + 
  geom_bar(fill = "purple") + 
  labs(title = "Bar Chart of CD Account", x = "CD Account", y = "Count")

ggplot(data, aes(x = as.factor(Online))) + 
  geom_bar(fill = "orange") + 
  labs(title = "Bar Chart of Online", x = "Online", y = "Count")

# Correlation plot
numeric_data <- data %>% select(Age, Experience, Income, CCAvg, Mortgage)
cor_matrix <- cor(numeric_data)
corrplot(cor_matrix, method = "circle")

# Split data into training and testing sets
set.seed(123)
train_index <- createDataPartition(data$PersonalLoan, p = 0.7, list = FALSE)
train_data <- data[train_index, ]
test_data <- data[-train_index, ]

# Train a Decision Tree model
tree_model <- rpart(PersonalLoan ~ ., data = train_data, method = "class")
rpart.plot(tree_model)

# Predict on the test set
tree_predictions <- predict(tree_model, test_data, type = "class")

# Normalize the numeric data
normalize <- function(x) {
  return ((x - min(x)) / (max(x) - min(x)))
}

normalized_data <- as.data.frame(lapply(data[,c(2:6, 10)], normalize))
normalized_data$PersonalLoan <- data$PersonalLoan

# Split normalized data into training and testing sets
train_data <- normalized_data[train_index, ]
test_data <- normalized_data[-train_index, ]

# Train a K-NN model
knn_model <- knn(train = train_data[, -7], test = test_data[, -7], cl = train_data$PersonalLoan, k = 5)

# Confusion matrix for Decision Tree
confusionMatrix(tree_predictions, test_data$PersonalLoan)

# Confusion matrix for K-NN
confusionMatrix(knn_model, test_data$PersonalLoan)
# Confusion matrix for Decision Tree
confusion_matrix_tree <- confusionMatrix(tree_predictions, test_data$PersonalLoan)
print(confusion_matrix_tree)
# Confusion matrix for K-NN
confusion_matrix_knn <- confusionMatrix(knn_model, test_data$PersonalLoan)
print(confusion_matrix_knn)
