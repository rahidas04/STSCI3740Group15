#Comparing the models


library(tidyverse)

# Load the validation results from each model.
logistic <- read.csv("outputs/logistic_regression/validation_metrics.csv")
tree <- read.csv("outputs/decision_tree/validation_metrics.csv")
forest <- read.csv("outputs/random_forest/validation_metrics.csv")
boosting <- read.csv("outputs/boosting/validation_metrics.csv")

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

#Compare the ROC-AUC scores of all four models.
p <- ggplot(comparison, aes(x = model, y = roc_auc)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Model Comparison",
    x = "Model",
    y = "Validation ROC-AUC"
  ) +
  theme_minimal()
print(p)


#Save the table and graph for the final report.
dir.create("outputs/model_comparison", recursive = TRUE, showWarnings = FALSE)

write.csv(comparison, "outputs/model_comparison/results.csv", row.names = FALSE)
ggsave("outputs/model_comparison/comparison.png", p, width = 7, height = 5)