# R/01_clean.R
library(tidyverse)
library(janitor)
library(here)

# 1. Load raw data (handling the BOM in the first column)
raw_data <- read.csv("data/raw/student_data.csv", fileEncoding = "UTF-8-BOM")

# 2. Clean and transform
cleaned_data <- raw_data %>%
  clean_names() %>% # Fixes column names (e.g., STUDENT ID -> student_id)
  rename(
    final_grade = grade,
    course_id = course_id
  ) %>%
  # Create a binary target for classification (0,1,2 = At Risk; 3-7 = Safe)
  mutate(
    at_risk = ifelse(final_grade <= 2, 1, 0),
    at_risk = as.factor(at_risk)
  )

# 3. Check for duplicates and missing values
cat("Missing values:", sum(is.na(cleaned_data)), "\n")
cat("Duplicate rows:", sum(duplicated(cleaned_data)), "\n")

# 4. Save the cleaned dataset
# We save it to the processed folder, keeping the original raw file untouched
write.csv(cleaned_data, "data/processed/cleaned_data.csv", row.names = FALSE)
print("Data cleaning complete. Saved to data/processed/cleaned_data.csv")