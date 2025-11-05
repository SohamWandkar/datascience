# Load the 'readxl' library to read Excel files
library(readxl)

# Read data from the specified Excel file
# Make sure the file path and sheet name (if multiple sheets) are correct
excel_data <- read_excel("C:/Users/sarth/Downloads/Data Science Course 2/Data.xlsx")

# Display the first six rows of the dataset to preview the data
head(excel_data)
# Load the XML package which provides functions for reading and parsing XML files
library(XML)

# Parse the XML file located at the given path and store it as an XML document object
xmlfile <- xmlParse("C:/Users/sarth/Downloads/sample_data.xml")

# Extract the root node of the XML document (the top-level element)
rootnode <- xmlRoot(xmlfile)

# Convert the XML tree (root node) into a data frame for easier analysis
xml_data <- xmlToDataFrame(rootnode)

# Display the first few rows of the resulting data frame
head(xml_data)
