# ===================================================
# Calculator Script: Basic Arithmetic Operations
# Author: [Your Name]
# Date: 2025-04-05
# Purpose: Compute and save basic arithmetic results
# Input: x, y (numeric scalars)
# Output: Console print + CSV file
# ===================================================

# --- USER INPUTS (modify as needed) ---
x <- 50
y <- 20

# --- DEFENSIVE PROGRAMMING: Validate inputs ---
if (!is.numeric(x) || !is.numeric(y) || length(x) != 1 || length(y) != 1) {
  stop("Error: x and y must be single numeric values.")
}
if (y == 0) {
  stop("Error: Division by zero is not allowed.")
}

# --- COMPUTE OPERATIONS ---
addition       <- x + y
subtraction    <- x - y
multiplication <- x * y
division       <- x / y
power          <- x^2
remainder      <- x %% y

# --- DISPLAY RESULTS TO CONSOLE ---
cat("=== CALCULATOR RESULTS ===\n")
cat(sprintf("Addition:        %g\n", addition))
cat(sprintf("Subtraction:     %g\n", subtraction))
cat(sprintf("Multiplication:  %g\n", multiplication))
cat(sprintf("Division:        %.4f\n", division))
cat(sprintf("Power (x^2):     %g\n", power))
cat(sprintf("Remainder (x%%y): %g\n", remainder))

# --- SAVE RESULTS TO FILE (PORTABLE PATH) ---
# Use a relative path or modify as needed for your system
output_dir <- "Data Science Course 2"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}
output_file <- file.path(output_dir, "calculator_results.csv")

# Create structured, named data frame
results_df <- data.frame(
  Operation = c("Addition", "Subtraction", "Multiplication", "Division", "Power", "Remainder"),
  Result = c(addition, subtraction, multiplication, division, power, remainder),
  stringsAsFactors = FALSE
)

# Write to CSV (human- and machine-readable)
write.csv(results_df, file = output_file, row.names = FALSE)

# Confirmation message
cat("\n Results saved to:", normalizePath(output_file), "\n")