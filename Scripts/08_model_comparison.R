#Comparing the models


library(tidyverse)
library(gt)

# Load the validation results from each model.
# Load final test results from all four models
logistic <- read.csv("outputs/logistic_regression/test_metrics.csv")
tree <- read.csv("outputs/decision_tree/test_metrics.csv")
forest <- read.csv("outputs/random_forest/test_metrics.csv")
boosting <- read.csv("outputs/boosting/test_metrics.csv")

logistic <- logistic %>% filter(model != "Logistic regression")

#Select each model's validation F1-optimized results.
logistic <- logistic %>% filter(rule == "Validation F1 optimized")
tree <- tree %>% filter(rule == "Validation F1 optimized")
forest <- forest %>% filter(rule == "Validation F1 optimized")
boosting <- boosting %>% filter(rule == "Validation F1 optimized")

#Combine the models into one table.
results <- bind_rows(
  "Logistic Regression" = logistic,
  "Decision Tree" = tree,
  "Random Forest" = forest,
  "Boosting" = boosting,
  .id = "model"
)

#Display the main evaluation metrics.
comparison <- results %>%
  select(model, accuracy, precision, recall, f1, roc_auc, pr_auc)
print(comparison)

#Create a professional model comparison table
#Format the model comparison results
nice_table <- comparison %>%
  gt() %>%
  tab_header(
    title = "Comparison of Machine Learning Models",
    subtitle = "Predicting 30-Day Hospital Readmission"
  ) %>%
  cols_label(
    model = "Model",
    accuracy = "Accuracy",
    precision = "Precision",
    recall = "Recall",
    f1 = "F1",
    roc_auc = "ROC-AUC",
    pr_auc = "PR-AUC"
  ) %>%
  fmt_number(
    columns = c(accuracy, precision, recall, f1, roc_auc, pr_auc),
    decimals = 3
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      columns = accuracy,
      rows = accuracy == max(accuracy)
    )
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      columns = precision,
      rows = precision == max(precision)
    )
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      columns = recall,
      rows = recall == max(recall)
    )
  ) %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_body(
      columns = c(f1, roc_auc, pr_auc),
      rows = model == "Boosting"
    )
  ) %>%
  tab_options(
    table.font.size = 12,
    heading.align = "left"
  )

nice_table
dir.create("outputs/model_comparison", recursive = TRUE, showWarnings = FALSE)
gtsave(nice_table, "outputs/model_comparison/model_table.png")