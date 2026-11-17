# ============================================================
# STSCI 3740 - Final Project
# 01_load_clean.R
# Predicting 30-Day Hospital Readmission
# ============================================================

# 1. LOAD PACKAGES
# Run this once in the Console if needed:
# install.packages("tidyverse")

library(tidyverse)

# 2. LOAD DATA
# Make sure diabetic_data.csv is inside the data folder.

df <- read_csv(
  "data/diabetic_data.csv",
  na = c("", "?"),
  show_col_types = FALSE
)

# Examine the original dataset
dim(df)
glimpse(df)
head(df)
summary(df)

# 3. CHECK READMISSION DISTRIBUTION
# <30 = Readmitted within 30 days
# >30 = Readmitted after 30 days
# NO  = Not readmitted

table(df$readmitted)
prop.table(table(df$readmitted)) * 100

# 4. CHECK MISSING VALUES
# Calculate the percentage of missing values in each column.

missing_pct <- colMeans(is.na(df)) * 100
print(sort(missing_pct, decreasing = TRUE))

# 5. REMOVE DUPLICATE ENCOUNTERS
# Each encounter_id represents one hospital encounter.
# Keep repeated patients because they may have multiple visits.

df <- df %>%
  distinct(encounter_id, .keep_all = TRUE)

# 6. REMOVE DEATH AND HOSPICE DISCHARGES
# These patients cannot be evaluated for ordinary
# hospital readmission in the same way.
# Codes: 11, 13, 14, 19, 20, 21

df <- df %>%
  filter(!discharge_disposition_id %in% c(11, 13, 14, 19, 20, 21))

# 7. REMOVE RECORDS WITHOUT A VALID TARGET OR PATIENT ID

df <- df %>%
  filter(
    !is.na(readmitted),
    readmitted %in% c("<30", ">30", "NO"),
    !is.na(patient_nbr)
  )

# 8. DROP WEIGHT
# Weight is missing for approximately 97% of patients.

df <- df %>%
  select(-weight)

# 9. HANDLE MISSING CATEGORICAL VALUES
# Replace missing categories with "Unknown".
# This lets us retain observations instead of deleting them.

categorical_cols <- c(
  "race", "gender", "payer_code", "medical_specialty",
  "diag_1", "diag_2", "diag_3"
)

df <- df %>%
  mutate(across(
    all_of(categorical_cols),
    ~ replace_na(as.character(.x), "Unknown")
  ))

# Replace invalid gender category
df <- df %>%
  mutate(
    gender = if_else(
      gender == "Unknown/Invalid",
      "Unknown",
      gender
    )
  )

# 10. CREATE BINARY TARGET VARIABLE
# Yes = Readmitted within 30 days
# No  = Readmitted after 30 days or not readmitted

df <- df %>%
  mutate(
    readmitted_30 = factor(
      if_else(readmitted == "<30", "Yes", "No"),
      levels = c("Yes", "No")
    )
  ) %>%
  select(-readmitted)

# Check target distribution
table(df$readmitted_30)
prop.table(table(df$readmitted_30)) * 100

# 11. CONVERT NUMERICAL VARIABLES
# These represent counts or quantities.

numeric_cols <- c(
  "time_in_hospital",
  "num_lab_procedures",
  "num_procedures",
  "num_medications",
  "number_outpatient",
  "number_emergency",
  "number_inpatient",
  "number_diagnoses"
)

df <- df %>%
  mutate(across(all_of(numeric_cols), as.numeric))

# 12. CONVERT CATEGORICAL VARIABLES TO FACTORS
# Keep encounter_id and patient_nbr as identifiers.
# Do not use these IDs as predictors in the models.

df <- df %>%
  mutate(across(
    -all_of(c(
      "encounter_id",
      "patient_nbr",
      "readmitted_30",
      numeric_cols
    )),
    as.factor
  ))

# 13. CHECK CLEANED DATA

cat("\n===== CLEANED DATA SUMMARY =====\n")

cat("Rows:", nrow(df), "\n")
cat("Columns:", ncol(df), "\n")
cat("Unique patients:", n_distinct(df$patient_nbr), "\n")

cat(
  "30-day readmission rate:",
  round(mean(df$readmitted_30 == "Yes") * 100, 2),
  "%\n"
)

# Check remaining missing values
missing_clean <- colMeans(is.na(df)) * 100
print(sort(missing_clean, decreasing = TRUE))

# Check final variable types
glimpse(df)

# 14. SAVE CLEANED DATA
# RDS preserves factor types for future modeling.
# The file will be used in 02_eda.R and later scripts.

saveRDS(df, "data/cleaned_data.rds")

cat("\nData cleaning completed successfully!\n")
cat("Saved to: data/cleaned_data.rds\n")
