#boostingmodel


library(gbm)
library(yardstick)

set.seed(3740)
#Load the same training and validation data used by the other models.
train <- readRDS("data/processed/train_processed.rds")
valid <- readRDS("data/processed/valid_processed.rds")

#Convert the target into 1 (Yes) and 0 (No).
train$y <- as.numeric(train$readmitted_30 == "Yes")
valid$y <- as.numeric(valid$readmitted_30 == "Yes")

#Remove the original categorical target so it is not used as a predictor.
train$readmitted_30 <- NULL
valid$readmitted_30 <- NULL

#Create an output folder for the results.
out <- "outputs/boosting"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

#Try different tree depths, learning rates, and numbers of trees.
best_auc <- -1
best_model <- NULL
best_trees <- 0
best_depth <- 0
best_rate <- 0
tuning_results <- data.frame()

for (depth in c(2, 4)) {
  for (rate in c(0.01, 0.1)) {
    
    #Fit 500 boosted trees using the training data.
    model <- gbm(
      y ~ .,
      data = train,
      distribution = "bernoulli",
      n.trees = 500,
      interaction.depth = depth,
      shrinkage = rate,
      verbose = FALSE
    )
    
    #Compare predictions using 100, 300, and 500 trees.
    for (trees in c(100, 300, 500)) {
      
      prob <- predict(
        model,
        newdata = valid,
        n.trees = trees,
        type = "response"
      )
      
      #Calculate validation ROC-AUC.
      truth <- factor(ifelse(valid$y == 1, "Yes", "No"),
                      levels = c("Yes", "No"))
      
      auc_value <- roc_auc_vec(
        truth, prob, event_level = "first"
      )
      
      #Save the tuning results.
      tuning_results <- rbind(
        tuning_results,
        data.frame(
          Trees = trees,
          Depth = depth,
          Learning_Rate = rate,
          ROC_AUC = auc_value
        )
      )
      
      #Keep the model with the highest validation ROC-AUC.
      if (auc_value > best_auc) {
        best_auc <- auc_value
        best_model <- model
        best_trees <- trees
        best_depth <- depth
        best_rate <- rate
      }
    }
  }
}

#Display tuning results from best to worst.
tuning_results <- tuning_results[
  order(-tuning_results$ROC_AUC), ]

print(tuning_results)

cat("Best trees:", best_trees, "\n")
cat("Best depth:", best_depth, "\n")
cat("Best learning rate:", best_rate, "\n")
cat("Best ROC-AUC:", round(best_auc, 3), "\n")

#Predict probabilities using the best boosting model.
prob <- predict(
  best_model,
  newdata = valid,
  n.trees = best_trees,
  type = "response"
)

truth <- factor(ifelse(valid$y == 1, "Yes", "No"),
                levels = c("Yes", "No"))

#Choose the probability cutoff with the highest validation F1.
thresholds <- seq(0.05, 0.95, by = 0.01)
f1_scores <- numeric(length(thresholds))

for (i in seq_along(thresholds)) {
  
  pred <- factor(
    ifelse(prob >= thresholds[i], "Yes", "No"),
    levels = c("Yes", "No")
  )
  
  f1_scores[i] <- f_meas_vec(
    truth, pred, event_level = "first"
  )
}

#Save the threshold with the highest F1 score.
best_threshold <- thresholds[which.max(f1_scores)]

cat("Best threshold:", best_threshold, "\n")


#Calculate the same metrics as the decision tree.

evaluate <- function(truth, prob, threshold) {
  
  pred <- factor(
    ifelse(prob >= threshold, "Yes", "No"),
    levels = c("Yes", "No")
  )
  
  #Calculate the confusion matrix values.
  tp <- sum(truth == "Yes" & pred == "Yes")
  fp <- sum(truth == "No" & pred == "Yes")
  tn <- sum(truth == "No" & pred == "No")
  fn <- sum(truth == "Yes" & pred == "No")
  
  #Calculate precision, recall, and F1.
  precision <- ifelse(tp + fp == 0, 0, tp / (tp + fp))
  recall <- tp / (tp + fn)
  specificity <- tn / (tn + fp)
  
  f1 <- ifelse(
    precision + recall == 0,
    0,
    2 * precision * recall / (precision + recall)
  )
  
  #Return all model evaluation metrics.
  data.frame(
    threshold = threshold,
    accuracy = mean(pred == truth),
    roc_auc = roc_auc_vec(truth, prob, event_level = "first"),
    pr_auc = pr_auc_vec(truth, prob, event_level = "first"),
    precision = precision,
    recall = recall,
    specificity = specificity,
    f1 = f1,
    tp = tp,
    fp = fp,
    tn = tn,
    fn = fn
  )
}

#Compare performance at 0.5 and the optimized threshold.
validation <- rbind(
  evaluate(truth, prob, 0.5),
  evaluate(truth, prob, best_threshold)
)

validation$rule <- c("Default 0.5", "Validation F1 optimized")
validation$model <- "Boosting"

print(validation)

#Display majority-class baseline accuracy.
cat("Majority baseline accuracy:", mean(truth == "No"), "\n")

#Identify the predictors used most by the boosting model.
importance <- summary(
  best_model,
  n.trees = best_trees,
  plotit = FALSE
)

print(head(importance, 10))

#Save feature importance results.
write.csv(
  importance,
  file.path(out, "variable_importance.csv"),
  row.names = FALSE
)


#Save tuning, metrics, and the selected model.

write.csv(
  tuning_results,
  file.path(out, "tuning_results.csv"),
  row.names = FALSE
)

write.csv(
  validation,
  file.path(out, "validation_metrics.csv"),
  row.names = FALSE
)

saveRDS(
  list(
    model = best_model,
    n.trees = best_trees,
    threshold = best_threshold,
    depth = best_depth,
    learning_rate = best_rate
  ),
  file.path(out, "boosting_bundle.rds")
)

#Plot how sensitivity and specificity change across thresholds.
roc <- roc_curve(
  data.frame(truth = truth, prob = prob),
  truth, prob,
  event_level = "first"
)

png(file.path(out, "validation_roc.png"),
    width = 1200, height = 1000, res = 150)

plot(
  1 - roc$specificity, roc$sensitivity,
  type = "l",
  col = "steelblue",
  lwd = 2,
  xlab = "False Positive Rate",
  ylab = "True Positive Rate",
  main = "Boosting ROC Curve"
)

abline(0, 1, lty = 2, col = "gray")
dev.off()

#Plot precision against recall for different thresholds.
pr <- pr_curve(
  data.frame(truth = truth, prob = prob),
  truth, prob,
  event_level = "first"
)

png(file.path(out, "validation_pr.png"),
    width = 1200, height = 1000, res = 150)

plot(
  pr$recall, pr$precision,
  type = "l",
  col = "steelblue",
  lwd = 2,
  xlab = "Recall",
  ylab = "Precision",
  main = "Boosting Precision-Recall Curve"
)

abline(h = mean(truth == "Yes"), lty = 2, col = "gray")
dev.off()

#Only set TRUE after all models and thresholds are finalized.
RUN_FINAL_TEST <- FALSE

if (RUN_FINAL_TEST) {
  
  #Load the untouched testing dataset.
  test <- readRDS("data/processed/test_processed.rds")
  
  #Prepare the binary target.
  test$y <- as.numeric(test$readmitted_30 == "Yes")
  test$readmitted_30 <- NULL
  
  test_truth <- factor(
    ifelse(test$y == 1, "Yes", "No"),
    levels = c("Yes", "No")
  )
  
  #Predict probabilities on the test dataset.
  test_prob <- predict(
    best_model,
    newdata = test,
    n.trees = best_trees,
    type = "response"
  )
  
  #Calculate final test metrics using both thresholds.
  test_results <- rbind(
    evaluate(test_truth, test_prob, 0.5),
    evaluate(test_truth, test_prob, best_threshold)
  )
  
  test_results$rule <- c(
    "Default 0.5",
    "Validation F1 optimized"
  )
  
  test_results$model <- "Boosting"
  
  print(test_results)
  
  #Save final test results.
  write.csv(
    test_results,
    file.path(out, "test_metrics.csv"),
    row.names = FALSE
  )
}

#Confirm that boosting results have been saved.
cat("\nboosting model finished\n")

