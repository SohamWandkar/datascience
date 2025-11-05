#--------------------------------------------------
# CORRELATION ANALYSIS: IRIS DATASET
#--------------------------------------------------

# Load the built-in iris dataset
data(iris)

# Compute the correlation matrix for the first four numeric columns
cor_matrix <- cor(iris[, 1:4])

# Print the correlation matrix
print(cor_matrix)

#--------------------------------------------------
# CORRELATION ANALYSIS: APPLE STOCK DATA
#--------------------------------------------------

# Read the Apple finance dataset from CSV
apple <- read.csv("C:/Users/sarth/Downloads/Data Science Course 2/finance-charts-apple.csv")

# Identify numeric columns in the dataset
num_cols <- sapply(apple, is.numeric)

# Subset only numeric columns
apple_num <- apple[, num_cols]

# Compute correlation matrix (ignoring missing values)
cor_matrix_apple <- cor(apple_num, use = "complete.obs")

# Print Apple correlation matrix
print(cor_matrix_apple)

#--------------------------------------------------
# VISUALIZATION: CORRELATION PLOTS
#--------------------------------------------------

# Load corrplot library for correlation heatmaps
library(corrplot)

# Corrplot for the Iris dataset
corrplot(cor_matrix,
         method = "color",
         addCoef.col = "black",   # add correlation values in black
         tl.col = "black",        # text color for labels
         number.cex = 0.7)        # size of correlation numbers

# Custom color palette for Apple correlation plot
col <- colorRampPalette(c("red", "white", "blue"))(200)

# Corrplot for Apple stock numeric data
corrplot(cor_matrix_apple,
         method = "color",
         col = col,
         addCoef.col = "black",
         tl.col = "black",
         tl.srt = 45,             # tilt the variable names
         number.cex = 0.8,        # size of correlation numbers
         cl.cex = 0.8)            # color legend text size

#--------------------------------------------------
# ANOVA (Analysis of Variance): IRIS DATA
#--------------------------------------------------

# Perform one-way ANOVA to see if Sepal.Length differs among Species
anova_result <- aov(Sepal.Length ~ Species, data = iris)

# Display ANOVA summary
summary(anova_result)

# Perform ANCOVA (ANOVA + Covariate) with Sepal.Width as covariate
ancova_result <- aov(Sepal.Length ~ Species + Sepal.Width, data = iris)

# Display ANCOVA summary
summary(ancova_result)

#--------------------------------------------------
# ANOVA: APPLE STOCK DATA
#--------------------------------------------------

# Read the finance dataset again for ANOVA
df <- read.csv("C:/Users/sarth/Downloads/Data Science Course 2/finance-charts-apple.csv")

# Convert 'direction' column to factor (categorical variable)
df$direction <- as.factor(df$direction)

# Perform ANOVA to test if AAPL.Close differs by 'direction'
anova_model <- aov(AAPL.Close ~ direction, data = df)

# Show ANOVA summary
summary(anova_model)

# Post-hoc test (Tukey's HSD) for multiple comparisons
TukeyHSD(anova_model)

# Boxplot to visualize difference in AAPL.Close by direction
boxplot(AAPL.Close ~ direction, data = df,
        main = "ANOVA: Apple Close Price by Direction",
        xlab = "Direction",
        ylab = "Close Price",
        col = c("skyblue", "lightgreen"))

# Perform ANCOVA: test AAPL.Close by direction while controlling for Volume
ancova_model <- aov(AAPL.Close ~ AAPL.Volume + direction, data = df)
summary(ancova_model)

#--------------------------------------------------
# LINEAR REGRESSION & RESIDUAL ANALYSIS: APPLE STOCK
#--------------------------------------------------

# Load ggplot2 for regression visualization
library(ggplot2)

# Read Apple stock dataset again for regression
df <- read.csv("C:/Users/sarth/Downloads/Data Science Course 2/finance-charts-apple.csv")

# Convert Date column to Date format
df$Date <- as.Date(df$Date)

# Convert Date to numeric format for regression (days since origin)
df$Date_ordinal <- as.numeric(df$Date)

# Fit a simple linear regression model: Close Price vs Date
model <- lm(AAPL.Close ~ Date_ordinal, data = df)

# Predict Close Prices using the model
df$Predicted <- predict(model, df)

# Compute residuals (difference between actual and predicted)
df$Residuals <- df$AAPL.Close - df$Predicted

# Calculate Root Mean Square Error (RMSE) as accuracy metric
rmse <- sqrt(mean(df$Residuals^2))
print(paste("RMSE:", rmse))

#--------------------------------------------------
# VISUALIZATION: REGRESSION LINE AND RESIDUALS
#--------------------------------------------------

# Plot actual vs predicted Close Prices
ggplot(df, aes(x = Date, y = AAPL.Close)) +
  geom_point(color = "blue", alpha = 0.6) +                 # actual points
  geom_line(aes(y = Predicted), color = "red", size = 1) +  # regression line
  labs(title = "Linear Regression on Apple Stock",
       x = "Date", y = "Close Price") +
  theme_minimal()

# Plot residuals to check how well model fits
ggplot(df, aes(x = Date, y = Residuals)) +
  geom_point(color = "darkgreen", alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Residuals (Deviation from Regression)",
       x = "Date", y = "Residuals") +
  theme_minimal()
