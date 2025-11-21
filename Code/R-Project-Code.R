#BLANK SCRIPT

# Load necessary package (optional but helpful)
library(dplyr)

# Read the CSV file
data <- read.csv("../Data/LifeExpectancy_PCA.csv", stringsAsFactors = FALSE)

# Remove all rows with any missing (NA or empty) values
clean_data <- data %>%
  filter(if_all(everything(), ~ . != "" & !is.na(.)))
# (Optional) Check the dimensions before and after cleaning
cat("Before cleaning:", nrow(data), "rows\n")
cat("After cleaning:", nrow(clean_data), "rows\n")

# View the cleaned data
head(clean_data)

# (Optional) Save the cleaned data to a new CSV file
#write.csv(clean_data, "./Life_Expectancy_PCA_clean.csv", row.names = FALSE)
