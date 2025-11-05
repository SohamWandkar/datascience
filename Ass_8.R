# ------------------------------------------------------------
# AMAZON PRODUCT RATING ANALYSIS USING LOGISTIC REGRESSION
# ------------------------------------------------------------

# Load required libraries
library(dplyr)
library(caret)
install.packages("entropy")  # Run only once
library(entropy)

# ------------------------------------------------------------
# Step 1: Load dataset
# ------------------------------------------------------------
df <- read.csv("C:/Users/marya/OneDrive/Desktop/amazon.csv", stringsAsFactors = FALSE)

# ------------------------------------------------------------
# Step 2: Data Cleaning and Transformation
# ------------------------------------------------------------
df <- df %>%
  mutate(
    discounted_price = as.numeric(gsub("[₹,]", "", discounted_price)),
    actual_price = as.numeric(gsub("[₹,]", "", actual_price)),
    rating = as.numeric(gsub("[^0-9.]", "", rating)),
    rating_count = as.numeric(gsub("[^0-9]", "", rating_count))
  )

# ------------------------------------------------------------
# Step 3: Handle Missing Values (Impute with Mean)
# ------------------------------------------------------------
df$rating[is.na(df$rating)] <- mean(df$rating, na.rm = TRUE)
df$rating_count[is.na(df$rating_count)] <- mean(df$rating_count, na.rm = TRUE)

# ------------------------------------------------------------
# Step 4: Create Rating Category (Binary Classification)
# ------------------------------------------------------------
df <- df %>%
  mutate(rating_cat = ifelse(rating >= 4, "High", "Low")) %>%
  mutate(rating_cat = factor(rating_cat))

# ------------------------------------------------------------
# Step 5: Log Transformation to Normalize Skewed Features
# ------------------------------------------------------------
df <- df %>%
  mutate(
    log_discounted = log(discounted_price + 1),
    log_actual = log(actual_price + 1),
    log_rating_count = log(rating_count + 1)
  )

# ------------------------------------------------------------
# Step 6: Train-Test Split (80% Train, 20% Test)
# ------------------------------------------------------------
set.seed(123)
train_index <- createDataPartition(df$rating_cat, p = 0.8, list = FALSE)
train_data <- df[train_index, ]
test_data  <- df[-train_index, ]

# ------------------------------------------------------------
# Step 7: Handle Class Imbalance using Weights
# ------------------------------------------------------------
class_counts <- table(train_data$rating_cat)
weight_high <- as.numeric(class_counts["Low"] / sum(class_counts))
weight_low  <- as.numeric(class_counts["High"] / sum(class_counts))

weights <- ifelse(train_data$rating_cat == "High", weight_high, weight_low)

# ------------------------------------------------------------
# Step 8: Build Logistic Regression Model
# ------------------------------------------------------------
log_model <- glm(
  rating_cat ~ log_discounted + log_actual + discount_percentage + log_rating_count,
  family = "binomial",
  data = train_data,
  weights = weights
)

# ------------------------------------------------------------
# Step 9: Predict Probabilities on Test Data
# ------------------------------------------------------------
log_pred_prob <- predict(log_model, test_data, type = "response")

# ------------------------------------------------------------
# Step 10: Find Optimal Threshold using F1 Score
# ------------------------------------------------------------
thresholds <- seq(0.1, 0.9, by = 0.01)
f1_scores <- numeric(length(thresholds))

for (i in seq_along(thresholds)) {
  pred <- factor(ifelse(log_pred_prob >= thresholds[i], "High", "Low"))
  cm <- confusionMatrix(pred, test_data$rating_cat, positive = "High")
  
  precision <- cm$byClass["Precision"]
  recall <- cm$byClass["Sensitivity"]
  
  f1_scores[i] <- 2 * (precision * recall) / (precision + recall)
}

best_threshold <- thresholds[which.max(f1_scores)]

# ------------------------------------------------------------
# Step 11: Evaluate Model at Best Threshold
# ------------------------------------------------------------
log_pred <- factor(ifelse(log_pred_prob >= best_threshold, "High", "Low"))
conf_matrix <- confusionMatrix(log_pred, test_data$rating_cat, positive = "High")

accuracy <- conf_matrix$overall['Accuracy']
precision <- conf_matrix$byClass['Precision']
recall <- conf_matrix$byClass['Sensitivity']
f1_score <- 2 * ((precision * recall) / (precision + recall))

cat("\n--- Logistic Regression Evaluation ---\n")
cat("Best Threshold :", round(best_threshold, 2), "\n")
cat("Accuracy       :", round(accuracy, 4), "\n")
cat("Precision      :", round(precision, 4), "\n")
cat("Recall         :", round(recall, 4), "\n")
cat("F1 Score       :", round(f1_score, 4), "\n")

# ------------------------------------------------------------
# Step 12: Descriptive Statistics for Discounted Price
# ------------------------------------------------------------
mean_discounted <- mean(df$discounted_price, na.rm = TRUE)
median_discounted <- median(df$discounted_price, na.rm = TRUE)
mode_discounted <- as.numeric(names(sort(table(df$discounted_price), decreasing = TRUE)[1]))
iqr_discounted <- IQR(df$discounted_price, na.rm = TRUE)

cat("\n--- Descriptive Statistics (Discounted Price) ---\n")
cat("Mean   :", mean_discounted, "\n")
cat("Median :", median_discounted, "\n")
cat("Mode   :", mode_discounted, "\n")
cat("IQR    :", iqr_discounted, "\n")

# ------------------------------------------------------------
# Step 13: Entropy Calculation for Rating
# ------------------------------------------------------------
entropy_rating <- entropy(discretize(df$rating, numBins = 10))
cat("\nEntropy of Rating:", round(entropy_rating, 4), "\n")
