# Load required libraries
library(dplyr)
library(caret)
library(rpart)
library(rpart.plot)
library(e1071)
library(ggplot2)

# Load dataset
df <- read.csv("C:/Users/marya/OneDrive/Desktop/amazon.csv", stringsAsFactors = FALSE)

# Data cleaning and transformation
df <- df %>%
  mutate(
    discounted_price = as.numeric(gsub("[₹,]", "", discounted_price)),
    actual_price = as.numeric(gsub("[₹,]", "", actual_price)),
    rating = as.numeric(gsub("[^0-9.]", "", rating)),
    rating_count = as.numeric(gsub("[^0-9]", "", rating_count))
  )

# Handle missing values
df$rating[is.na(df$rating)] <- mean(df$rating, na.rm = TRUE)
df$rating_count[is.na(df$rating_count)] <- mean(df$rating_count, na.rm = TRUE)

# Create categorical rating variable
df <- df %>%
  mutate(
    rating_cat = ifelse(rating >= 4, "High", "Low"),
    rating_cat = factor(rating_cat)
  )

# Log transformations
df <- df %>%
  mutate(
    log_discounted = log(discounted_price + 1),
    log_actual = log(actual_price + 1),
    log_rating_count = log(rating_count + 1)
  )

# Split data into training and testing sets
set.seed(123)
train_index <- createDataPartition(df$rating_cat, p = 0.8, list = FALSE)
train_data <- df[train_index, ]
test_data <- df[-train_index, ]

# Train Decision Tree model
tree_model <- rpart(
  rating_cat ~ log_discounted + log_actual + discount_percentage + log_rating_count,
  data = train_data,
  method = "class",
  parms = list(split = "information")
)

# Plot Decision Tree
rpart.plot(tree_model)

# Model Prediction
tree_pred <- predict(tree_model, test_data, type = "class")

# Evaluation Metrics
conf_matrix <- confusionMatrix(tree_pred, test_data$rating_cat, positive = "High")

accuracy <- conf_matrix$overall['Accuracy']
precision <- conf_matrix$byClass['Precision']
recall <- conf_matrix$byClass['Sensitivity']
f1_score <- 2 * ((precision * recall) / (precision + recall))

# Print performance metrics
cat("Accuracy :", accuracy, "\n")
cat("Precision:", precision, "\n")
cat("Recall   :", recall, "\n")
cat("F1 Score :", f1_score, "\n")

# Visualization of Decision Boundaries
plot_data <- train_data %>%
  select(log_discounted, log_actual, rating_cat)

x_range <- seq(min(plot_data$log_discounted), max(plot_data$log_discounted), length.out = 100)
y_range <- seq(min(plot_data$log_actual), max(plot_data$log_actual), length.out = 100)

grid <- expand.grid(
  log_discounted = x_range,
  log_actual = y_range
)

grid$pred <- predict(tree_model, newdata = grid, type = "class")

# Plot
ggplot() +
  geom_point(
    data = plot_data,
    aes(x = log_discounted, y = log_actual, color = rating_cat),
    alpha = 0.6
  ) +
  geom_tile(
    data = grid,
    aes(x = log_discounted, y = log_actual, fill = pred),
    alpha = 0.2
  ) +
  scale_color_manual(values = c("Low" = "red", "High" = "green")) +
  scale_fill_manual(values = c("Low" = "pink", "High" = "lightgreen")) +
  labs(
    title = "Decision Tree Classifier Decision Boundaries",
    x = "Log Discounted Price",
    y = "Log Actual Price"
  ) +
  theme_minimal()
