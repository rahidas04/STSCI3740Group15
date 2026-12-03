library(randomForest)
library(yardstick)
set.seed(3740)

# Keep the existing patient-level splits and preprocessing
data_dir <- 'data/processed'
out <- 'outputs/random_forest'
dir.create(out, recursive = TRUE, showWarnings = FALSE)
train <- readRDS(file.path(data_dir, 'train_processed.rds'))
valid <- readRDS(file.path(data_dir, 'valid_processed.rds'))
names(train) <- make.names(names(train))
names(valid) <- make.names(names(valid))
stopifnot(identical(names(train), names(valid)), !anyNA(train), !anyNA(valid),
          !any(c('patient_nbr', 'encounter_id', 'readmitted') %in% names(train)))
train$readmitted_30 <- factor(train$readmitted_30, levels = c('Yes', 'No'))
valid$readmitted_30 <- factor(valid$readmitted_30, levels = c('Yes', 'No'))
stopifnot(!anyNA(train$readmitted_30), !anyNA(valid$readmitted_30),
          all(table(train$readmitted_30) > 0), all(table(valid$readmitted_30) > 0))

# Score probability predictions; Yes is the positive class.
metrics <- function(truth, prob, threshold) {
  pred <- factor(ifelse(prob >= threshold, 'Yes', 'No'), levels = c('Yes', 'No'))
  tp <- sum(truth == 'Yes' & pred == 'Yes'); fp <- sum(truth == 'No' & pred == 'Yes')
  tn <- sum(truth == 'No' & pred == 'No'); fn <- sum(truth == 'Yes' & pred == 'No')
  precision <- if (tp+fp == 0) 0 else tp/(tp+fp)
  recall <- tp/(tp+fn)
  data.frame(threshold = threshold, accuracy = (tp+tn)/length(truth),
             roc_auc = roc_auc_vec(truth, prob, event_level = 'first'),
             pr_auc = pr_auc_vec(truth, prob, event_level = 'first'),
             precision = precision, recall = recall, specificity = tn/(tn+fp),
             f1 = if (precision+recall == 0) 0 else 2*precision*recall/(precision+recall),
             tp = tp, fp = fp, tn = tn, fn = fn)
}

# Fit forests over a grid of mtry and nodesize
# Select hyperparameters by validation ROC-AUC only; no test access.
p <- ncol(train) - 1
grid <- expand.grid(mtry = c(6, round(sqrt(p)), 25, 50),
                    nodesize = c(5, 25, 100))
TUNE_NTREE <- 300
results <- vector('list', nrow(grid))
for (i in seq_len(nrow(grid))) {
  cat('Fitting', i, 'of', nrow(grid), ': mtry =', grid$mtry[i],
      ', nodesize =', grid$nodesize[i], '\n')
  set.seed(3740)
  fit <- randomForest(readmitted_30 ~ ., data = train,
                      mtry = grid$mtry[i], nodesize = grid$nodesize[i],
                      ntree = TUNE_NTREE)
  prob <- predict(fit, newdata = valid, type = 'prob')[, 'Yes']
  results[[i]] <- data.frame(
    mtry = grid$mtry[i], nodesize = grid$nodesize[i], ntree = TUNE_NTREE,
    roc_auc = roc_auc_vec(valid$readmitted_30, prob, event_level = 'first'),
    pr_auc = pr_auc_vec(valid$readmitted_30, prob, event_level = 'first'))
}
tuning <- do.call(rbind, results)
# In the case of ties in validation ROC-AUC, PR-AUC is used.
tuning <- tuning[order(-tuning$roc_auc, -tuning$pr_auc), ]
write.csv(tuning, file.path(out, 'tuning_results.csv'), row.names = FALSE)
print(tuning)
best <- tuning[1, ]
cat('\nBest setting: mtry =', best$mtry, ', nodesize =', best$nodesize, '\n')

# Forest with optimized hyperparamters
set.seed(3740)
rf_fit <- randomForest(readmitted_30 ~ ., data = train,
                       mtry = best$mtry, nodesize = best$nodesize,
                       ntree = 500, importance = TRUE)
print(rf_fit)
saveRDS(rf_fit, file.path(out, 'random_forest_model.rds'))

# Tune classification threshold on validation, not testing.
valid_prob <- predict(rf_fit, newdata = valid, type = 'prob')[, 'Yes']
thresholds <- sort(unique(c(0.5, valid_prob)))
# Avoid recomputing threshold-independent AUCs for every candidate.
threshold_scores <- do.call(rbind, lapply(thresholds, function(t) {
  pos <- valid_prob >= t
  tp <- sum(pos & valid$readmitted_30 == 'Yes')
  fp <- sum(pos & valid$readmitted_30 == 'No')
  fn <- sum(!pos & valid$readmitted_30 == 'Yes')
  data.frame(threshold = t, f1 = if (2*tp+fp+fn == 0) 0 else 2*tp/(2*tp+fp+fn))
}))
threshold_scores <- threshold_scores[order(-threshold_scores$f1, -threshold_scores$threshold), ]
write.csv(threshold_scores, file.path(out, 'threshold_tuning.csv'), row.names = FALSE)
threshold <- threshold_scores$threshold[1]
cat('Validation-F1-optimal threshold:', threshold, '\n')
saveRDS(list(model = rf_fit, threshold = threshold, tuning = best),
        file.path(out, 'random_forest_bundle.rds'))
validation <- rbind(metrics(valid$readmitted_30, valid_prob, 0.5),
                    metrics(valid$readmitted_30, valid_prob, threshold))
validation$rule <- c('Default 0.5', 'Validation F1 optimized')
write.csv(validation, file.path(out, 'validation_metrics.csv'), row.names = FALSE)
print(validation)
cat('Validation majority-class accuracy:', mean(valid$readmitted_30 == 'No'), '\n')
cat('Validation no-skill PR reference (prevalence):', mean(valid$readmitted_30 == 'Yes'), '\n')

# Plots and feature importance
imp <- importance(rf_fit)
imp_df <- data.frame(variable = rownames(imp), imp, row.names = NULL)
imp_df <- imp_df[order(-imp_df$MeanDecreaseGini), ]
write.csv(imp_df, file.path(out, 'variable_importance.csv'), row.names = FALSE)
png(file.path(out, 'variable_importance.png'), width = 1800, height = 1400, res = 160)
varImpPlot(rf_fit, n.var = 20, main = 'Random forest variable importance')
dev.off()
roc <- roc_curve(data.frame(truth = valid$readmitted_30, prob = valid_prob), truth, prob, event_level = 'first')
png(file.path(out, 'validation_roc.png'), width = 1200, height = 1000, res = 150)
plot(1 - roc$specificity, roc$sensitivity, type = 'l', lwd = 2,
     xlab = 'False positive rate', ylab = 'True positive rate',
     main = 'Random forest: validation ROC curve')
abline(0, 1, lty = 2)
dev.off()
pr <- pr_curve(data.frame(truth = valid$readmitted_30, prob = valid_prob), truth, prob, event_level = 'first')
png(file.path(out, 'validation_pr.png'), width = 1200, height = 1000, res = 150)
plot(pr$recall, pr$precision, type = 'l', lwd = 2,
     xlab = 'Recall', ylab = 'Precision',
     main = 'Random forest: validation precision-recall curve')
abline(h = mean(valid$readmitted_30 == 'Yes'), lty = 2)
dev.off()

# Final evaluation: only enable after the team freezes all model choices.
RUN_FINAL_TEST <- FALSE
if (RUN_FINAL_TEST) {
  test <- readRDS(file.path(data_dir, 'test_processed.rds'))
  names(test) <- make.names(names(test))
  stopifnot(identical(names(train), names(test)), !anyNA(test))
  test$readmitted_30 <- factor(test$readmitted_30, levels = c('Yes', 'No'))
  test_prob <- predict(rf_fit, newdata = test, type = 'prob')[, 'Yes']
  test_metrics <- rbind(metrics(test$readmitted_30, test_prob, 0.5),
                        metrics(test$readmitted_30, test_prob, threshold))
  test_metrics$rule <- c('Default 0.5', 'Validation F1 optimized')
  test_metrics$model <- 'Random forest'
  write.csv(test_metrics, file.path(out, 'test_metrics.csv'), row.names = FALSE)
  write.csv(data.frame(truth = test$readmitted_30, probability_yes = test_prob,
                       predicted_class = ifelse(test_prob >= threshold, 'Yes', 'No')),
            file.path(out, 'test_predictions.csv'), row.names = FALSE)
  print(test_metrics)
}
cat('Random forest outputs saved in', out, '\n')