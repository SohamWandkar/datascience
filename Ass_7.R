# ------------------------------------------------------------
# MULTIPLE LINEAR REGRESSION ON PIMA INDIANS DIABETES DATA
# ------------------------------------------------------------

# Load required library
library(caTools)

# ------------------------------------------------------------
# Step 1: Load dataset and assign column names
# ------------------------------------------------------------
col_names <- c("Pregnancies", "Glucose", "BloodPressure", "SkinThickness",
               "Insulin", "BMI", "DiabetesPedigree", "Age", "Outcome")

data <- read.csv("C:\\Users\\sarth\\Downloads\\Data Science Course 2\\pima-indians-diabetes.data.txt",
                 header = FALSE, col.names = col_names)

# ------------------------------------------------------------
# Step 2: Replace invalid zeros with NA
# ------------------------------------------------------------
zero_vars <- c("Glucose", "BloodPressure", "SkinThickness", "Insulin", "BMI")

for (var in zero_vars) {
  data[[var]][data[[var]] == 0] <- NA
}

# ------------------------------------------------------------
# Step 3: Impute missing values using MEDIAN
# ------------------------------------------------------------
for (var in zero_vars) {
  data[[var]][is.na(data[[var]])] <- median(data[[var]], na.rm = TRUE)
}

# ------------------------------------------------------------
# Step 4: Correlation matrix among continuous predictors
# ------------------------------------------------------------
continuous_vars <- c("Glucose", "BloodPressure", "SkinThickness", "Insulin", "BMI", "Age")
cor_matrix <- cor(data[continuous_vars], use = "complete.obs")

cat("Correlation Matrix:\n")
print(round(cor_matrix, 2))

# ------------------------------------------------------------
# Step 5: Build multiple regression model (Full Data)
# ------------------------------------------------------------
model1 <- lm(Glucose ~ Pregnancies + BloodPressure + SkinThickness + Insulin +
               BMI + DiabetesPedigree + Age, data = data)

cat("\n--- Model Summary (Full Data) ---\n")
summary(model1)

# ------------------------------------------------------------
# Step 6: Train-Test Split (70% Train, 30% Test)
# ------------------------------------------------------------
set.seed(123)
split <- sample.split(data$Glucose, SplitRatio = 0.7)
train <- subset(data, split == TRUE)
test <- subset(data, split == FALSE)

# ------------------------------------------------------------
# Step 7: Train model on training set
# ------------------------------------------------------------
model2 <- lm(Glucose ~ Pregnancies + BloodPressure + SkinThickness + Insulin +
               BMI + DiabetesPedigree + Age, data = train)

# ------------------------------------------------------------
# Step 8: Predictions and performance metrics
# ------------------------------------------------------------
train_pred <- predict(model2, newdata = train)
test_pred  <- predict(model2, newdata = test)

# Compute R-squared and RMSE
train_rsq  <- cor(train_pred, train$Glucose)^2
test_rsq   <- cor(test_pred, test$Glucose)^2

train_rmse <- sqrt(mean((train_pred - train$Glucose)^2))
test_rmse  <- sqrt(mean((test_pred - test$Glucose)^2))

# Output metrics
cat("\n--- Model Performance ---\n")
cat("Train R²:", round(train_rsq, 4), "\n")
cat("Test R²:", round(test_rsq, 4), "\n")
cat("Train RMSE:", round(train_rmse, 2), "\n")
cat("Test RMSE:", round(test_rmse, 2), "\n")

# ------------------------------------------------------------
# Step 9: Diagnose fitting issues
# ------------------------------------------------------------
if (test_rmse > train_rmse * 1.2) {
  cat("Warning: Possible OVERFITTING (test error significantly higher).\n")
} else if (train_rmse > 30) {
  cat("Warning: Possible UNDERFITTING (high training error).\n")
} else {
  cat("Model appears to generalize well.\n")
}

# ------------------------------------------------------------
# Step 10: Plot residuals to check for patterns
# ------------------------------------------------------------
plot(model2$fitted.values, model2$residuals,
     xlab = "Fitted Values", ylab = "Residuals",
     main = "Residuals vs Fitted Values")
abline(h = 0, col = "red", lty = 2)

# ------------------------------------------------------------
# Step 11: Evaluate test set performance in detail
# ------------------------------------------------------------
predictions <- predict(model2, newdata = test)

# Compute key regression metrics
rmse <- sqrt(mean((predictions - test$Glucose)^2))
mae  <- mean(abs(predictions - test$Glucose))
rsq  <- cor(predictions, test$Glucose)^2

# Output results
cat("\n--- Test Set Performance ---\n")
cat("RMSE (Root Mean Squared Error):", round(rmse, 2), "\n")
cat("MAE (Mean Absolute Error):", round(mae, 2), "\n")
cat("R-squared:", round(rsq, 4), "\n")

# ------------------------------------------------------------
# Step 12: Contextual interpretation
# ------------------------------------------------------------
mean_glucose <- mean(test$Glucose)

cat("\n--- Interpretation ---\n")
cat("- Average Glucose in test set:", round(mean_glucose, 1), "\n")
cat("- Typical prediction error (MAE): ±", round(mae, 1), "mg/dL\n")

# Adjusted R-squared from model (penalizes extra predictors)
adj_rsq <- summary(model2)$adj.r.squared
cat("Adjusted R-squared (train):", round(adj_rsq, 4), "\n")
