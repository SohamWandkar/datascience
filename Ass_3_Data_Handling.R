# Load the Apple Finance dataset directly from Plotly's GitHub repository
finance_charts_apple <- read.csv(
  "https://raw.githubusercontent.com/plotly/datasets/master/finance-charts-apple.csv",
  header = FALSE
)

# Display the first six rows of the dataset
head(finance_charts_apple)
# Load the Apple Finance dataset from a local directory
finance_charts_apple <- read.csv(
  "C:/Users/sarth/Downloads/Data Science Course 2/finance-charts-apple.csv",
  header = FALSE
)

# Display the first six rows of the dataset
head(finance_charts_apple)
# Load the Pima Indians Diabetes dataset from an online source
txtdata <- read.table(
  "https://raw.githubusercontent.com/SlaERT/portfoliumm/refs/heads/main/pima-indians-diabetes.data.txt",
  header = TRUE
)

# Display the first six rows of the dataset
head(txtdata)

# Read the data file from the specified path
# 'header = TRUE' means the first line of the file contains column names
txtdata <- read.table("C:/Users/sarth/Downloads/Data Science Course 2/pima-indians-diabetes.data.txt", 
                      header = TRUE)

# Display the first six rows of the dataset
head(txtdata)
# Set a seed value to make the random numbers reproducible
set.seed(123)

# Create a data frame with three columns: ID, Name, and Marks
data <- data.frame(
  ID = 1:10,                                  # IDs from 1 to 10
  Name = paste("Student", 1:10),              # Names like Student1, Student2, etc.
  Marks = sample(50:100, 10, replace = TRUE)  # Random marks between 50 and 100
)

# Print the data frame to view its content
print(data)

# Save the data frame as a CSV file in the specified directory
# 'row.names = FALSE' prevents adding row numbers to the CSV file
write.csv(data, file = "C:/Users/sarth/Downloads/Data Science Course 2/output.csv", row.names = FALSE)

# Print a confirmation message after successful file creation
cat("File has been saved successfully at C:/Users/sarth/Downloads/Data Science Course 2")
