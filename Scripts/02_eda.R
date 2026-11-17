# ============================================================
# STSCI 3740 - Final Project
# 02_eda.R
# Exploratory Data Analysis: 30-Day Hospital Readmission
# ============================================================

# 1. LOAD PACKAGES

library(tidyverse)

# 2. LOAD CLEANED DATA
# Make sure you have already run 01_load_clean.R.

df <- readRDS("data/cleaned_data.rds")

# Create folder for EDA outputs
dir.create("outputs/eda", recursive = TRUE, showWarnings = FALSE)

# Examine dataset
dim(df)
glimpse(df)
summary(df)

# ============================================================
# 3. READMISSION DISTRIBUTION
# ============================================================

# Calculate the number and percentage of encounters
# readmitted within 30 days.

readmission_summary <- df %>%
  count(readmitted_30) %>%
  mutate(percent = round(n / sum(n) * 100, 2))

print(readmission_summary)

# Bar chart of 30-day readmission
p1 <- ggplot(df, aes(x = readmitted_30, fill = readmitted_30)) +
  geom_bar() +
  labs(
    title = "Distribution of 30-Day Readmission",
    x = "Readmitted Within 30 Days",
    y = "Number of Encounters"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p1)

ggsave("outputs/eda/readmission_distribution.png",
       p1, width = 7, height = 5, dpi = 300)

# ============================================================
# 4. READMISSION RATE BY AGE GROUP
# ============================================================

# Examine whether readmission rates differ by patient age.

age_summary <- df %>%
  group_by(age) %>%
  summarise(
    total = n(),
    readmitted = sum(readmitted_30 == "Yes"),
    readmission_rate = mean(readmitted_30 == "Yes") * 100,
    .groups = "drop"
  )

print(age_summary)

p2 <- ggplot(age_summary,
             aes(x = age, y = readmission_rate)) +
  geom_col(fill = "#4C78A8") +
  labs(
    title = "30-Day Readmission Rate by Age Group",
    x = "Age Group",
    y = "Readmission Rate (%)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p2)

ggsave("outputs/eda/readmission_by_age.png",
       p2, width = 8, height = 5, dpi = 300)

# ============================================================
# 5. READMISSION RATE BY GENDER
# ============================================================

gender_summary <- df %>%
  group_by(gender) %>%
  summarise(
    total = n(),
    readmission_rate = mean(readmitted_30 == "Yes") * 100,
    .groups = "drop"
  )

print(gender_summary)

p3 <- ggplot(gender_summary,
             aes(x = gender, y = readmission_rate)) +
  geom_col(fill = "#72B7B2") +
  labs(
    title = "30-Day Readmission Rate by Gender",
    x = "Gender",
    y = "Readmission Rate (%)"
  ) +
  theme_minimal()

print(p3)

ggsave("outputs/eda/readmission_by_gender.png",
       p3, width = 7, height = 5, dpi = 300)

# ============================================================
# 6. READMISSION RATE BY RACE
# ============================================================

race_summary <- df %>%
  group_by(race) %>%
  summarise(
    total = n(),
    readmission_rate = mean(readmitted_30 == "Yes") * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(readmission_rate))

print(race_summary)

p4 <- ggplot(race_summary,
             aes(x = reorder(race, readmission_rate),
                 y = readmission_rate)) +
  geom_col(fill = "#F58518") +
  coord_flip() +
  labs(
    title = "30-Day Readmission Rate by Race",
    x = "Race",
    y = "Readmission Rate (%)"
  ) +
  theme_minimal()

print(p4)

ggsave("outputs/eda/readmission_by_race.png",
       p4, width = 8, height = 5, dpi = 300)

# ============================================================
# 7. PREVIOUS INPATIENT VISITS
# ============================================================

# Examine whether patients with more previous inpatient
# visits have higher readmission rates.
#
# Group visits to make the graph easier to interpret.

df <- df %>%
  mutate(
    inpatient_group = case_when(
      number_inpatient == 0 ~ "0",
      number_inpatient == 1 ~ "1",
      number_inpatient == 2 ~ "2",
      number_inpatient >= 3 ~ "3+",
      TRUE ~ NA_character_
    ),
    inpatient_group = factor(
      inpatient_group,
      levels = c("0", "1", "2", "3+")
    )
  )

inpatient_summary <- df %>%
  filter(!is.na(inpatient_group)) %>%
  group_by(inpatient_group) %>%
  summarise(
    total = n(),
    readmission_rate = mean(readmitted_30 == "Yes") * 100,
    .groups = "drop"
  )

print(inpatient_summary)

p5 <- ggplot(inpatient_summary,
             aes(x = inpatient_group, y = readmission_rate)) +
  geom_col(fill = "#B279A2") +
  labs(
    title = "Readmission Rate by Previous Inpatient Visits",
    x = "Number of Previous Inpatient Visits",
    y = "Readmission Rate (%)"
  ) +
  theme_minimal()

print(p5)

ggsave("outputs/eda/readmission_by_inpatient.png",
       p5, width = 7, height = 5, dpi = 300)

# ============================================================
# 8. TIME SPENT IN HOSPITAL
# ============================================================

# Compare length of stay for patients with and without
# 30-day readmission.

length_summary <- df %>%
  group_by(readmitted_30) %>%
  summarise(
    mean_stay = mean(time_in_hospital, na.rm = TRUE),
    median_stay = median(time_in_hospital, na.rm = TRUE),
    .groups = "drop"
  )

print(length_summary)

p6 <- ggplot(df,
             aes(x = readmitted_30, y = time_in_hospital,
                 fill = readmitted_30)) +
  geom_boxplot() +
  labs(
    title = "Hospital Length of Stay by Readmission Status",
    x = "Readmitted Within 30 Days",
    y = "Time in Hospital (Days)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p6)

ggsave("outputs/eda/length_of_stay.png",
       p6, width = 7, height = 5, dpi = 300)

# ============================================================
# 9. NUMBER OF MEDICATIONS
# ============================================================

# Examine whether medication count differs between
# readmitted and non-readmitted encounters.

medication_summary <- df %>%
  group_by(readmitted_30) %>%
  summarise(
    mean_medications = mean(num_medications, na.rm = TRUE),
    median_medications = median(num_medications, na.rm = TRUE),
    .groups = "drop"
  )

print(medication_summary)

p7 <- ggplot(df,
             aes(x = readmitted_30, y = num_medications,
                 fill = readmitted_30)) +
  geom_boxplot(outlier.alpha = 0.1) +
  labs(
    title = "Number of Medications by Readmission Status",
    x = "Readmitted Within 30 Days",
    y = "Number of Medications"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p7)

ggsave("outputs/eda/number_of_medications.png",
       p7, width = 7, height = 5, dpi = 300)

# ============================================================
# 10. EMERGENCY VISITS
# ============================================================

# Investigate whether previous emergency visits
# are associated with readmission.

df <- df %>%
  mutate(
    emergency_group = case_when(
      number_emergency == 0 ~ "0",
      number_emergency == 1 ~ "1",
      number_emergency >= 2 ~ "2+",
      TRUE ~ NA_character_
    ),
    emergency_group = factor(
      emergency_group,
      levels = c("0", "1", "2+")
    )
  )

emergency_summary <- df %>%
  filter(!is.na(emergency_group)) %>%
  group_by(emergency_group) %>%
  summarise(
    total = n(),
    readmission_rate = mean(readmitted_30 == "Yes") * 100,
    .groups = "drop"
  )

print(emergency_summary)

p8 <- ggplot(emergency_summary,
             aes(x = emergency_group, y = readmission_rate)) +
  geom_col(fill = "#E45756") +
  labs(
    title = "Readmission Rate by Previous Emergency Visits",
    x = "Previous Emergency Visits",
    y = "Readmission Rate (%)"
  ) +
  theme_minimal()

print(p8)

ggsave("outputs/eda/readmission_by_emergency.png",
       p8, width = 7, height = 5, dpi = 300)

# ============================================================
# 11. NUMERICAL VARIABLE CORRELATIONS
# ============================================================

# Examine correlations between numerical predictors.
# Correlation does not imply causation.

numeric_data <- df %>%
  select(where(is.numeric))

correlation_matrix <- cor(
  numeric_data,
  use = "pairwise.complete.obs"
)

print(round(correlation_matrix, 2))

correlation_df <- as.data.frame(
  as.table(correlation_matrix)
)

p9 <- ggplot(correlation_df,
             aes(x = Var1, y = Var2, fill = Freq)) +
  geom_tile() +
  scale_fill_gradient2(
    low = "#B2182B",
    mid = "white",
    high = "#2166AC",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  labs(
    title = "Correlation Between Numerical Predictors",
    x = "",
    y = "",
    fill = "Correlation"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p9)

ggsave("outputs/eda/correlation_heatmap.png",
       p9, width = 9, height = 7, dpi = 300)

# ============================================================
# 12. SAVE SUMMARY TABLES
# ============================================================

write_csv(readmission_summary,
          "outputs/eda/readmission_summary.csv")

write_csv(age_summary,
          "outputs/eda/age_summary.csv")

write_csv(gender_summary,
          "outputs/eda/gender_summary.csv")

write_csv(race_summary,
          "outputs/eda/race_summary.csv")

write_csv(inpatient_summary,
          "outputs/eda/inpatient_summary.csv")

write_csv(length_summary,
          "outputs/eda/length_summary.csv")

write_csv(medication_summary,
          "outputs/eda/medication_summary.csv")

write_csv(emergency_summary,
          "outputs/eda/emergency_summary.csv")

write_csv(
  correlation_df,
  "outputs/eda/correlation_matrix.csv"
)

# ============================================================
# 13. FINAL EDA SUMMARY
# ============================================================

cat("\n========================================\n")
cat("EXPLORATORY DATA ANALYSIS COMPLETED\n")
cat("========================================\n")

cat("Total encounters:", nrow(df), "\n")

cat(
  "30-day readmission rate:",
  round(mean(df$readmitted_30 == "Yes") * 100, 2),
  "%\n"
)

cat("\nAll EDA plots and tables saved in outputs/eda/\n")
cat("\nNext step: 03_split_preprocess.R\n")