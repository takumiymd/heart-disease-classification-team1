# STAT 1100: GROUP PROJECT
# Team 1
# since: November 11, 2026


# Required Packages ----
install.packages("caret")
install.packages("rpart")
install.packages("rpart.plot")
library(caret)
library(rpart)
library(rpart.plot)
# Step1: Load and clean Clinical Health Data ----

heart_url <- "https://raw.githubusercontent.com/takumiymd/heart-disease-classification-team1/refs/heads/main/data/heart.csv"

heart_data <- read.csv(heart_url)

#Convert the numerical target to a descriptive category factor

write.csv(heart_data, "data/heart_original.csv", row.names = FALSE)

heart_data$target <- factor(heart_data$target,
                            levels =c(0, 1),
                            labels = c("No_Disease", "Disease"))

#removing duplicates

heart_data <- unique(heart_data)
write.csv(heart_data, "data/heart_cleaned.csv", row.names = FALSE)

# Step2: Balanced 80/20 Data Partitioning ----

set.seed(123)

train_index <- createDataPartition(heart_data$target,p=0.80,list=FALSE)

train_data <- heart_data[train_index,]

test_data <- heart_data[-train_index,]

table(train_data$target)

write.csv(train_data, "data/train_data.csv", row.names = FALSE)
write.csv(test_data, "data/test_data.csv", row.names = FALSE)

# Step3: 10-Fold Cross-Validation for Tuning CP ----

# Set up 10-fold cross-validation to evaluate accuracy across 10 random train splits
cv_settings <- trainControl(method = "cv", number = 10)

# Search across 10 candidate Complexity Parameter (CP) values to prevent overfitting
tuned_tree <- train(
  target ~ .,
  data = train_data,
  method = "rpart",
  trControl = cv_settings,
  tuneLength = 10
)  

# Render optimization curve comparing cross-validation accuracy against CP values
plot(tuned_tree, main = "Group Project: Cross-Validation Accuracy vs. Complexity Parameter (CP)")

# Step4: Unseen Predictions and Matrix Table Evaluation ----

# Predict outcomes on independent test data
predictions <- predict(tuned_tree, newdata = test_data)

# Create a baseline confusion matrix table
confusion_table <- table(Actual = test_data$target, Predicted = predictions)

print("--- Test Set Confusion Matrix Table ---")
print(confusion_table)

# Calculate final test accuracy rate from the table metrics
correct_counts <- sum(diag(confusion_table)) # Adds top-left and bottom-right correct boxes
total_counts <- sum(confusion_table)         # Adds all four boxes together
test_accuracy <- correct_counts / total_counts

cat("\nFinal Calculated Test Accuracy Rate:", round(test_accuracy * 100, 2), "%\n")

# Sensitivity: proportion of actual Disease cases correctly identified
sensitivity <- confusion_table["Disease", "Disease"] /
  sum(confusion_table["Disease", ])

# Specificity: proportion of actual No_Disease cases correctly identified
specificity <- confusion_table["No_Disease", "No_Disease"] /
  sum(confusion_table["No_Disease", ])

cat("Test sensitivity:", round(sensitivity * 100, 2), "%\n")
cat("Test specificity:", round(specificity * 100, 2), "%\n")
