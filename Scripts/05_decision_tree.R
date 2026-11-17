library(rpart)
library(rpart.plot)
library(yardstick)
set.seed(3740)

# Keep the existing patient-level splits and preprocessing.
data_dir <- 'data/processed'
out <- 'outputs/decision_tree'
dir.create(out, recursive = TRUE, showWarnings = FALSE)
train <- readRDS(file.path(data_dir, 'train_processed.rds'))
valid <- readRDS(file.path(data_dir, 'valid_processed.rds'))
stopifnot(identical(names(train), names(valid)), !anyNA(train), !anyNA(valid),
          !any(c('patient_nbr','encounter_id','readmitted') %in% names(train)))
train$readmitted_30 <- factor(train$readmitted_30, levels = c('Yes','No'))
valid$readmitted_30 <- factor(valid$readmitted_30, levels = c('Yes','No'))
stopifnot(!anyNA(train$readmitted_30), !anyNA(valid$readmitted_30),
          all(table(train$readmitted_30) > 0), all(table(valid$readmitted_30) > 0))

# Score probability predictions; Yes is the positive class.
metrics <- function(truth, prob, threshold) {
  pred <- factor(ifelse(prob >= threshold, 'Yes', 'No'), levels = c('Yes','No'))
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

# Fit deliberately flexible trees and prune via complexity parameter.
# Select hyperparameters by validation ROC-AUC only; no test access.
grid <- expand.grid(cp = c(0, 0.0001, 0.0005, 0.001, 0.002, 0.005, 0.01),
                    maxdepth = c(3, 5, 8, 12), minsplit = c(50, 200))
base_grid <- unique(grid[c('maxdepth','minsplit')])
results <- list(); models <- list(); k <- 0L
for (i in seq_len(nrow(base_grid))) {
  depth <- base_grid$maxdepth[i]; ms <- base_grid$minsplit[i]
  grown <- rpart(readmitted_30 ~ ., data = train, method = 'class',
                 parms = list(split = 'gini'),
                 control = rpart.control(cp = 0, maxdepth = depth,
                                         minsplit = ms, minbucket = floor(ms/3), xval = 0))
  for (cp in grid$cp[grid$maxdepth == depth & grid$minsplit == ms]) {
    k <- k+1L
    tree <- prune(grown, cp = cp)
    prob <- predict(tree, newdata = valid, type = 'prob')[, 'Yes']
    models[[k]] <- tree
    results[[k]] <- data.frame(id = k, cp = cp, maxdepth = depth, minsplit = ms,
      leaves = sum(tree$frame$var == '<leaf>'),
      roc_auc = roc_auc_vec(valid$readmitted_30, prob, event_level = 'first'),
      pr_auc = pr_auc_vec(valid$readmitted_30, prob, event_level = 'first'))
  }
}
tuning <- do.call(rbind, results)
# Prefer smaller trees when validation AUC is tied.
tuning <- tuning[order(-tuning$roc_auc, tuning$leaves, -tuning$cp), ]
write.csv(tuning, file.path(out, 'tuning_results.csv'), row.names = FALSE)
best <- tuning[1, ]; tree <- models[[best$id]]
print(best)
saveRDS(tree, file.path(out, 'decision_tree_model.rds'))

# Tune classification threshold on validation, not testing.
valid_prob <- predict(tree, newdata = valid, type = 'prob')[, 'Yes']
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
threshold <- threshold_scores$threshold[1]
write.csv(threshold_scores, file.path(out, 'threshold_tuning.csv'), row.names = FALSE)
saveRDS(list(model = tree, threshold = threshold, tuning = best), file.path(out, 'decision_tree_bundle.rds'))
validation <- rbind(metrics(valid$readmitted_30, valid_prob, 0.5),
                    metrics(valid$readmitted_30, valid_prob, threshold))
validation$rule <- c('Default 0.5', 'Validation F1 optimized')
write.csv(validation, file.path(out, 'validation_metrics.csv'), row.names = FALSE)
print(validation)
cat('Validation majority-class accuracy:', mean(valid$readmitted_30 == 'No'), '\n')
cat('Validation no-skill PR reference (prevalence):', mean(valid$readmitted_30 == 'Yes'), '\n')

# Plots and feature importance
png(file.path(out, 'decision_tree.png'), width = 2400, height = 1600, res = 180)
rpart.plot(tree, type = 2, extra = 104, fallen.leaves = TRUE, main = '30-day readmission: pruned CART')
dev.off()
imp <- tree$variable.importance
importance <- if (length(imp)) data.frame(variable = names(imp), importance = as.numeric(imp)) else data.frame(variable = character(), importance = numeric())
write.csv(importance, file.path(out, 'variable_importance.csv'), row.names = FALSE)
if (nrow(importance)) {
  top <- head(importance, 15)
  png(file.path(out, 'variable_importance.png'), width = 1800, height = 1200, res = 160)
  par(mar = c(5, 15, 3, 1)); barplot(rev(top$importance), names.arg = rev(top$variable), horiz = TRUE, las = 1, cex.names = 0.7, main = 'CART variable importance', xlab = 'rpart importance')
  dev.off()
}
png(file.path(out, 'validation_roc.png'), width = 1200, height = 1000, res = 150)
roc <- roc_curve(data.frame(truth = valid$readmitted_30, prob = valid_prob), truth, prob, event_level = 'first')
plot(1-roc$specificity, roc$sensitivity, type = 'l', lwd = 2, xlab = 'False positive rate', ylab = 'True positive rate', main = 'Validation ROC curve'); abline(0, 1, lty = 2)
dev.off()
png(file.path(out, 'validation_pr.png'), width = 1200, height = 1000, res = 150)
pr <- pr_curve(data.frame(truth = valid$readmitted_30, prob = valid_prob), truth, prob, event_level = 'first')
plot(pr$recall, pr$precision, type = 'l', lwd = 2, xlab = 'Recall', ylab = 'Precision', main = 'Validation precision-recall curve'); abline(h = mean(valid$readmitted_30 == 'Yes'), lty = 2)
dev.off()

# Final evaluation: only enable after the team freezes all model choices.
RUN_FINAL_TEST <- FALSE
if (RUN_FINAL_TEST) {
  test <- readRDS(file.path(data_dir, 'test_processed.rds'))
  stopifnot(identical(names(train), names(test)), !anyNA(test))
  test$readmitted_30 <- factor(test$readmitted_30, levels = c('Yes','No'))
  test_prob <- predict(tree, newdata = test, type = 'prob')[, 'Yes']
  test_metrics <- rbind(metrics(test$readmitted_30, test_prob, 0.5),
                        metrics(test$readmitted_30, test_prob, threshold))
  test_metrics$rule <- c('Default 0.5', 'Validation F1 optimized')
  test_metrics$model <- 'Decision tree'
  write.csv(test_metrics, file.path(out, 'test_metrics.csv'), row.names = FALSE)
  write.csv(data.frame(truth = test$readmitted_30, probability_yes = test_prob, predicted_class = ifelse(test_prob >= threshold, 'Yes', 'No')), file.path(out, 'test_predictions.csv'), row.names = FALSE)
  print(test_metrics)
}
cat('Decision tree outputs saved in', out, '\n')