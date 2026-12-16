# R/05_classification.R
library(tidyverse)
library(caret)
library(pROC)

data <- read.csv("data/processed/cleaned_data.csv")

# 1. Train/Test Split (80/20)
set.seed(42)
train_index <- createDataPartition(data$at_risk, p = 0.8, list = FALSE)
train_data <- data[train_index, ]
test_data <- data[-train_index, ]

# 2. Fit Logistic Regression
log_model <- glm(at_risk ~ x15 + x4, data = train_data, family = binomial)

# 3. Predict on Test Data
probabilities <- predict(log_model, test_data, type = "response")

# 4. Lower threshold (0.4 instead of 0.5) to catch imbalanced "At Risk" cases
threshold <- 0.4
actual    <- test_data$at_risk
predicted <- ifelse(probabilities > threshold, 1, 0)

cat("\n=== Threshold used:", threshold, "===\n")
cat("\n=== Actual class distribution ===\n")
print(table(actual))
cat("\n=== Predicted class distribution ===\n")
print(table(predicted))

# 5. Confusion Matrix (safe against missing classes)
conf_table <- table(Predicted = predicted, Actual = actual)
cat("\n=== CONFUSION MATRIX ===\n")
print(conf_table)

# 6. Metrics
if (all(c("0", "1") %in% rownames(conf_table)) && 
    all(c("0", "1") %in% colnames(conf_table))) {
  TP <- conf_table["1", "1"]
  TN <- conf_table["0", "0"]
  FP <- conf_table["1", "0"]
  FN <- conf_table["0", "1"]
  
  accuracy  <- (TP + TN) / sum(conf_table)
  precision <- TP / (TP + FP)
  recall    <- TP / (TP + FN)
  f1        <- 2 * (precision * recall) / (precision + recall)
  
  cat("\n=== PERFORMANCE METRICS ===\n")
  cat("Accuracy: ", round(accuracy, 4), "\n")
  cat("Precision:", round(precision, 4), "\n")
  cat("Recall:   ", round(recall, 4), "\n")
  cat("F1 Score: ", round(f1, 4), "\n")
} else {
  cat("\nWARNING: One class missing. Try lowering threshold further.\n")
}

# 7. ROC + AUC
if (length(unique(actual)) == 2) {
  roc_obj <- pROC::roc(response = actual, predictor = probabilities, quiet = TRUE)
  plot(roc_obj, main = "ROC Curve for At-Risk Classification", col = "blue", lwd = 2)
  cat("\n=== AUC ===\n")
  print(pROC::auc(roc_obj))
}

