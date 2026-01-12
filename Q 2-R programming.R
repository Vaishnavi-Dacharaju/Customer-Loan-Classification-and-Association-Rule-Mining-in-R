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