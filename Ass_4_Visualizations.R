#---------------------------------------
# FINANCE DATA VISUALIZATION
#---------------------------------------

# Read the finance dataset (Apple stock data) from a CSV file
finance <- read.csv("C:/Users/sarth/Downloads/Data Science Course 2/finance-charts-apple.csv")

# Create a boxplot to visualize the distribution of AAPL closing prices
boxplot(finance$AAPL.Close,
        main = "Finance: Boxplot of AAPL Close",
        ylab = "Closing Price",
        col = "lightblue")

# Create a scatter plot comparing the AAPL High vs Low prices
plot(finance$AAPL.High, finance$AAPL.Low,
     main = "Finance: Scatter Plot High vs Low",
     xlab = "High",
     ylab = "Low",
     col = "red",
     pch = 19)  # pch=19 gives solid circular points

#---------------------------------------
# DIABETES DATA VISUALIZATION
#---------------------------------------

# Read the diabetes dataset (Pima Indians Diabetes Data) from a text file
diabetes <- read.table("C:/Users/sarth/Downloads/Data Science Course 2/pima-indians- diabetes.data.txt", sep = ",")

# Assign column names to the diabetes dataset for better readability
colnames(diabetes) <- c("Pregnancies", "Glucose", "BloodPressure",
                        "SkinThickness", "Insulin", "BMI",
                        "DiabetesPedigree", "Age", "Outcome")

# Create a boxplot to show distribution of Glucose levels
boxplot(diabetes$Glucose,
        main = "Diabetes: Boxplot of Glucose",
        ylab = "Glucose",
        col = "lightgreen")

# Create a scatter plot comparing Age vs Glucose levels
plot(diabetes$Age, diabetes$Glucose,
     main = "Diabetes: Scatter Plot Age vs Glucose",
     xlab = "Age",
     ylab = "Glucose",
     col = "darkblue",
     pch = 19)

#---------------------------------------
# OUTLIER DETECTION
#---------------------------------------

# Boxplot to visualize outliers in AAPL trading volume
boxplot(finance$AAPL.Volume,
        main = "Finance: Outliers in Volume",
        col = "orange")

# Print the actual outlier values in AAPL Volume
print(boxplot.stats(finance$AAPL.Volume)$out)

# Boxplot to visualize outliers in SkinThickness for diabetes dataset
boxplot(diabetes$SkinThickness,
        main = "Diabetes: Outliers in SkinThickness",
        col = "pink")

# Print the actual outlier values in SkinThickness
print(boxplot.stats(diabetes$SkinThickness)$out)

#---------------------------------------
# HISTOGRAMS AND BAR CHARTS
#---------------------------------------

# Reload the finance dataset (to ensure fresh data)
finance <- read.csv("C:/Users/sarth/Downloads/Data Science Course 2/finance-charts-apple.csv")

# Create a histogram of AAPL closing prices
hist(finance$AAPL.Close,
     main = "Finance: Histogram of Close",
     xlab = "Closing Price",
     col = "lightblue",
     breaks = 20)

# Create a bar chart showing frequency of Volume ranges (grouped into 5 bins)
barplot(table(cut(finance$AAPL.Volume, breaks = 5)),
        main = "Finance: Bar Chart of Volume",
        col = "purple")

#---------------------------------------
# PIE CHART - AVERAGE PRICES
#---------------------------------------

# Compute average of Open, Close, High, and Low prices
avg_prices <- colMeans(finance[, c("AAPL.Open", "AAPL.Close", "AAPL.High", "AAPL.Low")], na.rm = TRUE)

# Create a pie chart showing the average of these price categories
pie(avg_prices,
    main = "Finance: Pie Chart of Avg Prices",
    col = rainbow(length(avg_prices)))

#---------------------------------------
# DIABETES VISUALIZATIONS (HISTOGRAM, BAR, PIE)
#---------------------------------------

# Create a histogram for BMI distribution
hist(diabetes$BMI,
     main = "Diabetes: Histogram of BMI",
     xlab = "BMI",
     col = "green",
     breaks = 20)

# Create a bar chart showing frequency of diabetes outcomes (0 = No, 1 = Yes)
barplot(table(diabetes$Outcome),
        main = "Diabetes: Bar Chart of Outcome",
        names.arg = c("No Diabetes", "Diabetes"),
        col = c("skyblue", "red"))

# Create a pie chart showing percentage of diabetes outcomes
pie(table(diabetes$Outcome),
    main = "Diabetes: Pie Chart of Outcome",
    labels = c("No Diabetes", "Diabetes"),
    col = c("skyblue", "red"))
