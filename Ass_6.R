#------------------------------------------------------------
# LAB 6A: LINEAR REGRESSION AND DATA SAMPLING (TELCO CHURN)
#------------------------------------------------------------

# Load necessary libraries
library(caTools)
library(ggplot2)

# Load dataset directly from GitHub
customer_churn <- read.csv("https://raw.githubusercontent.com/IBM/telco-customer-churn-on-icp4d/master/data/Telco-Customer-Churn.csv")

#---------------------------------------------
# DATA SAMPLING (Train-Test Split)
#---------------------------------------------

# Set random seed for reproducibility
set.seed(123)

# Split data into 70% training and 30% testing sets
split <- sample.split(customer_churn$Churn, SplitRatio = 0.7)
train <- subset(customer_churn, split == TRUE)
test  <- subset(customer_churn, split == FALSE)

#---------------------------------------------
# COVARIANCE AND CORRELATION
#---------------------------------------------

# Compute covariance between tenure and MonthlyCharges in training data
cov_val <- cov(train$tenure, train$MonthlyCharges)

# Compute correlation between tenure and MonthlyCharges
cor_val <- cor(train$tenure, train$MonthlyCharges)

# Display the results
print(paste("Covariance (Train):", cov_val))
print(paste("Correlation (Train):", cor_val))

#---------------------------------------------
# STANDARD DEVIATION CALCULATIONS
#---------------------------------------------

# Standard deviation of tenure and MonthlyCharges in train and test sets
sd_train_tenure <- sd(train$tenure)
sd_test_tenure  <- sd(test$tenure)

sd_train_charges <- sd(train$MonthlyCharges)
sd_test_charges  <- sd(test$MonthlyCharges)

# Print standard deviations
print(paste("Train Std Dev Tenure:", sd_train_tenure))
print(paste("Test Std Dev Tenure:", sd_test_tenure))
print(paste("Train Std Dev MonthlyCharges:", sd_train_charges))
print(paste("Test Std Dev MonthlyCharges:", sd_test_charges))

#---------------------------------------------
# LINEAR REGRESSION MODEL
#---------------------------------------------

# Build a simple linear regression model predicting MonthlyCharges using tenure
model <- lm(MonthlyCharges ~ tenure, data = train)

# Display model summary
summary(model)

#---------------------------------------------
# VISUALIZE REGRESSION LINE
#---------------------------------------------

ggplot() +
  geom_point(data = train, aes(x = tenure, y = MonthlyCharges),
             color = "blue", alpha = 0.6) +                      # Training points
  geom_point(data = test, aes(x = tenure, y = MonthlyCharges),
             color = "green", alpha = 0.6) +                     # Testing points
  geom_smooth(data = train, aes(x = tenure, y = MonthlyCharges),
              method = "lm", se = FALSE, color = "red") +        # Regression line
  labs(title = "Linear Regression: Tenure vs MonthlyCharges\n(Train = Blue, Test = Green)") +
  theme_minimal()

#------------------------------------------------------------
# LAB 6B: LOGISTIC REGRESSION (IRIS DATASET)
#------------------------------------------------------------

# Install and load Metrics library for error calculations
install.packages("Metrics")
library(Metrics)

# Load Iris dataset from GitHub
iris_data <- read.csv("https://raw.githubusercontent.com/uiuc-cse/data-fa14/gh-pages/data/iris.csv")

#---------------------------------------------
# DATA PREPARATION
#---------------------------------------------

# Convert Species column to binary (Setosa = 1, Others = 0)
iris_data$Species_bin <- ifelse(iris_data$species == "setosa", 1, 0)

#---------------------------------------------
# LOGISTIC REGRESSION MODEL
#---------------------------------------------

# Logistic regression using petal_length as predictor
log_model <- glm(Species_bin ~ petal_length, data = iris_data, family = "binomial")

# Display model summary
summary(log_model)

#---------------------------------------------
# MODEL PREDICTIONS
#---------------------------------------------

# Predict probabilities using logistic regression model
pred <- predict(log_model, iris_data, type = "response")

#---------------------------------------------
# MODEL EVALUATION (MAE & MSE)
#---------------------------------------------

MAE_val <- mae(iris_data$Species_bin, pred)
MSE_val <- mse(iris_data$Species_bin, pred)

cat("MAE:", MAE_val, "\n")
cat("MSE:", MSE_val, "\n")

# Compare model fit using null vs residual deviance
cat("Null Deviance:", log_model$null.deviance, "\n")
cat("Residual Deviance:", log_model$deviance, "\n")

#---------------------------------------------
# VISUALIZATION
#---------------------------------------------

# Plot logistic regression fit
plot(iris_data$petal_length, iris_data$Species_bin,
     main = "Logistic Regression on Iris",
     xlab = "Petal Length",
     ylab = "Probability of Setosa")

# Add logistic curve
curve(predict(log_model, data.frame(petal_length = x), type = "response"),
      add = TRUE, col = "red")

#------------------------------------------------------------
# LAB 6C: MULTIPLE LOGISTIC REGRESSION (ADMISSION DATA)
#------------------------------------------------------------

# Load additional required libraries
require(foreign)
require(MASS)

# Load UCLA admission dataset
admission <- read.csv("https://stats.idre.ucla.edu/stat/data/binary.csv")

# Convert 'rank' variable to a categorical factor
admission$rank <- factor(admission$rank)

#---------------------------------------------
# LOGISTIC REGRESSION MODEL
#---------------------------------------------

# Build model predicting admission based on GRE, GPA, and rank
admission_model <- glm(admit ~ gre + gpa + rank, data = admission, family = "binomial")

# Display model summary
summary(admission_model)

#---------------------------------------------
# MODEL FIT & PREDICTION
#---------------------------------------------

# Compare null and residual deviance (model fit)
cat("Null Deviance:", admission_model$null.deviance, "\n")
cat("Residual Deviance:", admission_model$deviance, "\n")

# Predict probabilities of admission
pred_probs <- predict(admission_model, admission, type = "response")

# Convert probabilities to binary classes (cutoff = 0.5)
pred_class <- ifelse(pred_probs > 0.5, 1, 0)

# Create confusion matrix comparing predictions with actual results
table(Predicted = pred_class, Actual = admission$admit)
