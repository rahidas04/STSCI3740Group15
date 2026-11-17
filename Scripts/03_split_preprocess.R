# ============================================================
# STSCI 3740 - Final Project
# 03_split_preprocess.R
# Train/Validation/Test Split and Data Preprocessing
# ============================================================

# 1. LOAD PACKAGES
# Run once in Console if needed:
# install.packages(c("tidyverse", "recipes"))

library(tidyverse)
library(recipes)

set.seed(3740)

# 2. LOAD CLEANED DATA
# Make sure 01_load_clean.R has already been run.

df <- readRDS("data/cleaned_data.rds")

# Create output folder
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

cat("Original dataset:", nrow(df), "rows\n")

# ============================================================
# 3. SPLIT DATA BY PATIENT
# ============================================================

# Some patients have multiple hospital encounters.
# We split by patient_nbr to prevent the same patient's
# records from appearing in training and testing sets.
#
# 60% Training   - Train machine learning models
# 20% Validation - Tune and compare models
# 20% Testing    - Final evaluation

patient_ids <- unique(df$patient_nbr)

# Randomize patients
patient_ids <- sample(patient_ids)

n_patients <- length(patient_ids)

n_train <- floor(0.60 * n_patients)
n_valid <- floor(0.20 * n_patients)

# Assign each patient to exactly one dataset
train_ids <- patient_ids[1:n_train]

valid_ids <- patient_ids[
  (n_train + 1):(n_train + n_valid)
]

test_ids <- patient_ids[
  (n_train + n_valid + 1):n_patients
]

# Create datasets
train_data <- df %>%
  filter(patient_nbr %in% train_ids)

valid_data <- df %>%
  filter(patient_nbr %in% valid_ids)

test_data <- df %>%
  filter(patient_nbr %in% test_ids)

# ============================================================
# 4. CHECK DATA SPLIT
# ============================================================

cat("\n===== DATA SPLIT =====\n")

cat("Training:", nrow(train_data), "encounters\n")
cat("Validation:", nrow(valid_data), "encounters\n")
cat("Testing:", nrow(test_data), "encounters\n")

cat("\nPercentages:\n")

cat("Training:",
    round(nrow(train_data) / nrow(df) * 100, 2), "%\n")

cat("Validation:",
    round(nrow(valid_data) / nrow(df) * 100, 2), "%\n")

cat("Testing:",
    round(nrow(test_data) / nrow(df) * 100, 2), "%\n")

# Check that patients do not overlap
stopifnot(
  length(intersect(train_ids, valid_ids)) == 0,
  length(intersect(train_ids, test_ids)) == 0,
  length(intersect(valid_ids, test_ids)) == 0
)

cat("\nNo patient overlap between datasets.\n")

# Note: Percentages are approximate because
# patients may have different numbers of encounters.

# ============================================================
# 5. CHECK CLASS DISTRIBUTION
# ============================================================

# Readmission is an imbalanced classification problem.
# Check whether outcome proportions are similar
# across training, validation, and testing sets.

get_readmission_rate <- function(data) {
  round(mean(data$readmitted_30 == "Yes") * 100, 2)
}

cat("\n===== 30-DAY READMISSION RATES =====\n")

cat("Training:",
    get_readmission_rate(train_data), "%\n")

cat("Validation:",
    get_readmission_rate(valid_data), "%\n")

cat("Testing:",
    get_readmission_rate(test_data), "%\n")

# We will evaluate models using metrics such as
# ROC-AUC, PR-AUC, precision, recall, and F1 score,
# rather than accuracy alone.

# ============================================================
# 6. REMOVE IDENTIFIER COLUMNS
# ============================================================

# encounter_id and patient_nbr are identifiers,
# not clinical predictor variables.
#
# We used patient_nbr for splitting, but these
# identifiers should not be included in the models.

train_model <- train_data %>%
  select(-encounter_id, -patient_nbr)

valid_model <- valid_data %>%
  select(-encounter_id, -patient_nbr)

test_model <- test_data %>%
  select(-encounter_id, -patient_nbr)

# ============================================================
# 7. CREATE PREPROCESSING RECIPE
# ============================================================

# A recipe applies the same preprocessing to all sets.
#
# IMPORTANT:
# The recipe is fitted using TRAINING data only.
# This prevents information from the validation and
# test sets from leaking into model training.

preprocess_recipe <- recipe(
  readmitted_30 ~ .,
  data = train_model
) %>%
  
  # Replace missing numerical values with the
  # median calculated from training data.
  step_impute_median(all_numeric_predictors()) %>%
  
  # Replace missing categorical values with Unknown.
  step_unknown(all_nominal_predictors()) %>%
  
  # Handle new categorical levels that appear
  # in validation or testing data.
  step_novel(all_nominal_predictors()) %>%
  
  # Combine rare categories into "other".
  # This is useful for diagnosis codes and
  # other categorical variables with many levels.
  step_other(
    all_nominal_predictors(),
    threshold = 0.01
  ) %>%
  
  # Standardize numerical predictors using
  # training-set mean and standard deviation.
  step_normalize(all_numeric_predictors()) %>%
  
  # Convert categorical variables into
  # numerical dummy variables (one-hot encoding).
  step_dummy(all_nominal_predictors()) %>%
  
  # Remove predictors with zero variance.
  step_zv(all_predictors())

# ============================================================
# 8. FIT PREPROCESSING ON TRAINING DATA
# ============================================================

# Estimate medians, means, standard deviations,
# category groupings, and dummy variable structure
# from training data only.

preprocess_fitted <- prep(
  preprocess_recipe,
  training = train_model
)

cat("\nPreprocessing recipe fitted successfully.\n")

# ============================================================
# 9. APPLY PREPROCESSING TO ALL DATASETS
# ============================================================

# Apply the SAME fitted transformations to the
# training, validation, and testing datasets.

train_processed <- bake(
  preprocess_fitted,
  new_data = train_model
)

valid_processed <- bake(
  preprocess_fitted,
  new_data = valid_model
)

test_processed <- bake(
  preprocess_fitted,
  new_data = test_model
)

# ============================================================
# 10. VERIFY PROCESSED DATASETS
# ============================================================

cat("\n===== PROCESSED DATA =====\n")

cat("Training dimensions:\n")
print(dim(train_processed))

cat("Validation dimensions:\n")
print(dim(valid_processed))

cat("Testing dimensions:\n")
print(dim(test_processed))

# Verify that all datasets have the same columns
stopifnot(
  identical(names(train_processed), names(valid_processed)),
  identical(names(train_processed), names(test_processed))
)

# Verify no missing predictors remain
stopifnot(
  !anyNA(train_processed),
  !anyNA(valid_processed),
  !anyNA(test_processed)
)

# Verify that the target variable is still present
stopifnot(
  "readmitted_30" %in% names(train_processed),
  "readmitted_30" %in% names(valid_processed),
  "readmitted_30" %in% names(test_processed)
)

cat("\nAll processed datasets have matching columns.\n")
cat("No missing values remain.\n")

# ============================================================
# 11. SAVE TRAINING, VALIDATION, AND TESTING DATA
# ============================================================

# Save processed datasets for later machine learning.
# RDS preserves the data types.

saveRDS(
  train_processed,
  "data/processed/train_processed.rds"
)

saveRDS(
  valid_processed,
  "data/processed/valid_processed.rds"
)

saveRDS(
  test_processed,
  "data/processed/test_processed.rds"
)

# Save the fitted preprocessing recipe
saveRDS(
  preprocess_fitted,
  "data/processed/preprocess_recipe.rds"
)

# Also save the original splits before preprocessing.
# These can be useful for models that handle
# categorical variables differently.

saveRDS(
  train_data,
  "data/processed/train_raw.rds"
)

saveRDS(
  valid_data,
  "data/processed/valid_raw.rds"
)

saveRDS(
  test_data,
  "data/processed/test_raw.rds"
)

# ============================================================
# 12. SAVE SPLIT SUMMARY
# ============================================================

split_summary <- tibble(
  dataset = c("Training", "Validation", "Testing"),
  encounters = c(
    nrow(train_data),
    nrow(valid_data),
    nrow(test_data)
  ),
  readmission_rate = c(
    get_readmission_rate(train_data),
    get_readmission_rate(valid_data),
    get_readmission_rate(test_data)
  )
)

print(split_summary)

write_csv(
  split_summary,
  "data/processed/split_summary.csv"
)

# ============================================================
# 13. FINAL SUMMARY
# ============================================================

cat("\n========================================\n")
cat("DATA PREPROCESSING COMPLETED\n")
cat("========================================\n")

cat("\nTraining encounters:", nrow(train_processed))
cat("\nValidation encounters:", nrow(valid_processed))
cat("\nTesting encounters:", nrow(test_processed))

cat("\n\nPredictors:",
    ncol(train_processed) - 1, "\n")

cat("\nFiles saved in data/processed/\n")

cat("\nNext step: 04_logistic_regression.R\n")

# ============================================================
# END OF SCRIPT
# ============================================================