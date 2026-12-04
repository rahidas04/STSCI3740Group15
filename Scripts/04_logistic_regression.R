# Logistic Regression (plain + penalized: ridge / elastic net / LASSO)
# Predict 30-day readmission (Yes = positive class).
# Uses the same patient-level splits and preprocessing as the other models.
# Run once in Console if needed:
# install.packages(c("glmnet", "yardstick"))

library(glmnet)
library(yardstick)
set.seed(3740)

data_dir <- 'data/processed'
out <- 'outputs/logistic_regression'
dir.create(out, recursive = TRUE, showWarnings = FALSE)

train <- readRDS(file.path(data_dir, 'train_processed.rds'))
valid <- readRDS(file.path(data_dir, 'valid_processed.rds'))
train_raw <- readRDS(file.path(data_dir, 'train_raw.rds'))
stopifnot(identical(names(train), names(valid)), !anyNA(train), !anyNA(valid),
          nrow(train) == nrow(train_raw))
train$readmitted_30 <- factor(train$readmitted_30, levels = c('Yes','No'))
valid$readmitted_30 <- factor(valid$readmitted_30, levels = c('Yes','No'))

# glm/glmnet model P(y = 1), so code Yes as 1 explicitly.
y_train <- as.integer(train$readmitted_30 == 'Yes')
x_train <- as.matrix(train[, setdiff(names(train), 'readmitted_30')])
x_valid <- as.matrix(valid[, setdiff(names(valid), 'readmitted_30')])

# Same metric function as 05_decision_tree.R so results are comparable.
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

# Pick the threshold that maximizes F1 on validation (never on test).
best_f1_threshold <- function(truth, prob) {
  ths <- sort(unique(c(0.5, prob)))
  f1 <- vapply(ths, function(t) {
    pos <- prob >= t
    tp <- sum(pos & truth == 'Yes'); fp <- sum(pos & truth == 'No'); fn <- sum(!pos & truth == 'Yes')
    if (2*tp+fp+fn == 0) 0 else 2*tp/(2*tp+fp+fn)
  }, numeric(1))
  ths[which.max(f1)]
}

# ============================================================
# 1. PLAIN LOGISTIC REGRESSION (baseline, all predictors)
# ============================================================
glm_fit <- glm(y ~ ., data = data.frame(y = y_train, x_train), family = binomial)
aliased <- names(coef(glm_fit))[is.na(coef(glm_fit))]
cat('Plain logistic: converged =', glm_fit$converged,
    '| aliased (dropped) predictors:', length(aliased), '\n')
glm_prob <- as.numeric(predict(glm_fit, newdata = data.frame(x_valid), type = 'response'))
glm_thr <- best_f1_threshold(valid$readmitted_30, glm_prob)

# Odds ratios with Wald 95% CIs, sorted by p-value
co <- summary(glm_fit)$coefficients
glm_table <- data.frame(term = rownames(co), estimate = co[, 1], std_error = co[, 2],
                        z = co[, 3], p_value = co[, 4],
                        odds_ratio = exp(co[, 1]),
                        or_low = exp(co[, 1] - 1.96*co[, 2]),
                        or_high = exp(co[, 1] + 1.96*co[, 2]))
glm_table <- glm_table[glm_table$term != '(Intercept)', ]
glm_table <- glm_table[order(glm_table$p_value), ]
write.csv(glm_table, file.path(out, 'glm_coefficients.csv'), row.names = FALSE)
cat('Significant predictors (p < 0.05):', sum(glm_table$p_value < 0.05), 'of', nrow(glm_table), '\n')

# ============================================================
# 2. PENALIZED LOGISTIC REGRESSION (glmnet)
# ============================================================
# 5-fold CV on training data with folds assigned by PATIENT, so the
# same patient never appears in both the fitting and held-out fold.
# Tune alpha (0 = ridge, 0.5 = elastic net, 1 = LASSO) and lambda.
patients <- unique(train_raw$patient_nbr)
patient_fold <- setNames(sample(rep(1:5, length.out = length(patients))), patients)
foldid <- as.integer(patient_fold[as.character(train_raw$patient_nbr)])

alphas <- c(0, 0.5, 1)
cv_fits <- list(); pen_results <- list()
for (a in alphas) {
  cv <- cv.glmnet(x_train, y_train, family = 'binomial', alpha = a,
                  foldid = foldid, type.measure = 'auc')
  cv_fits[[as.character(a)]] <- cv
  for (rule in c('lambda.min', 'lambda.1se')) {
    p <- as.numeric(predict(cv, newx = x_valid, s = rule, type = 'response'))
    pen_results[[length(pen_results) + 1]] <- data.frame(
      alpha = a, lambda_rule = rule, lambda = cv[[rule]],
      cv_auc = cv$cvm[cv$lambda == cv[[rule]]],
      nonzero = sum(coef(cv, s = rule)[-1] != 0),
      valid_roc_auc = roc_auc_vec(valid$readmitted_30, p, event_level = 'first'),
      valid_pr_auc = pr_auc_vec(valid$readmitted_30, p, event_level = 'first'))
  }
}
pen_tuning <- do.call(rbind, pen_results)
# Choose by validation ROC-AUC; prefer fewer predictors on ties.
pen_tuning <- pen_tuning[order(-round(pen_tuning$valid_roc_auc, 4), pen_tuning$nonzero), ]
write.csv(pen_tuning, file.path(out, 'penalized_tuning_results.csv'), row.names = FALSE)
print(pen_tuning)

best <- pen_tuning[1, ]
best_cv <- cv_fits[[as.character(best$alpha)]]
pen_prob <- as.numeric(predict(best_cv, newx = x_valid, s = best$lambda_rule, type = 'response'))
pen_thr <- best_f1_threshold(valid$readmitted_30, pen_prob)
pen_name <- c('0' = 'Ridge', '0.5' = 'Elastic net', '1' = 'LASSO')[as.character(best$alpha)]
cat('Selected penalized model:', pen_name, 'with', best$lambda_rule,
    '(', best$nonzero, 'nonzero coefficients )\n')

# Always keep a LASSO model too: its selected variables are the
# easiest to interpret in the report.
lasso_cv <- cv_fits[['1']]
lasso_coef <- as.matrix(coef(lasso_cv, s = 'lambda.1se'))
lasso_table <- data.frame(term = rownames(lasso_coef), coefficient = lasso_coef[, 1],
                          odds_ratio = exp(lasso_coef[, 1]))
lasso_table <- lasso_table[lasso_table$term != '(Intercept)' & lasso_table$coefficient != 0, ]
lasso_table <- lasso_table[order(-abs(lasso_table$coefficient)), ]
write.csv(lasso_table, file.path(out, 'lasso_selected_coefficients.csv'), row.names = FALSE)
cat('LASSO (lambda.1se) keeps', nrow(lasso_table), 'of', ncol(x_train), 'predictors\n')

saveRDS(list(glm = glm_fit, glm_threshold = glm_thr,
             penalized = best_cv, penalized_rule = best$lambda_rule,
             penalized_alpha = best$alpha, penalized_threshold = pen_thr,
             lasso = lasso_cv),
        file.path(out, 'logistic_bundle.rds'))

# ============================================================
# 3. VALIDATION METRICS
# ============================================================
validation <- rbind(metrics(valid$readmitted_30, glm_prob, 0.5),
                    metrics(valid$readmitted_30, glm_prob, glm_thr),
                    metrics(valid$readmitted_30, pen_prob, 0.5),
                    metrics(valid$readmitted_30, pen_prob, pen_thr))
validation$model <- rep(c('Logistic regression', paste(pen_name, 'logistic')), each = 2)
validation$rule <- rep(c('Default 0.5', 'Validation F1 optimized'), 2)
# Full plain-vs-penalized table for the report.
write.csv(validation, file.path(out, 'logistic_vs_penalized_metrics.csv'), row.names = FALSE)
print(validation)
# validation_metrics.csv holds only the selected (penalized) model, in the
# same two-row format as the other models, for 08_model_comparison.R.
write.csv(validation[3:4, ], file.path(out, 'validation_metrics.csv'), row.names = FALSE)
cat('Validation majority-class accuracy:', mean(valid$readmitted_30 == 'No'), '\n')

# ============================================================
# 4. PLOTS
# ============================================================
png(file.path(out, 'lasso_cv_curve.png'), width = 1400, height = 1000, res = 160)
plot(lasso_cv, main = 'LASSO: 5-fold patient-grouped CV (AUC)')
dev.off()

png(file.path(out, 'lasso_path.png'), width = 1400, height = 1000, res = 160)
plot(lasso_cv$glmnet.fit, xvar = 'lambda', main = 'LASSO coefficient paths')
abline(v = log(lasso_cv$lambda.1se), lty = 2)
dev.off()

top <- head(lasso_table, 15)
png(file.path(out, 'lasso_top_odds_ratios.png'), width = 1800, height = 1200, res = 160)
par(mar = c(5, 20, 3, 1))
barplot(rev(top$coefficient), names.arg = rev(top$term), horiz = TRUE, las = 1,
        cex.names = 0.7, col = ifelse(rev(top$coefficient) > 0, 'firebrick', 'steelblue'),
        xlab = 'Coefficient (log-odds); odds ratio = exp(coefficient)',
        main = 'LASSO (lambda.1se): largest effects on 30-day readmission')
abline(v = 0, lty = 2)
legend('bottomright', bty = 'n', fill = c('firebrick', 'steelblue'),
       legend = c('Raises readmission odds', 'Lowers readmission odds'))
dev.off()

roc_g <- roc_curve(data.frame(truth = valid$readmitted_30, prob = glm_prob), truth, prob, event_level = 'first')
roc_p <- roc_curve(data.frame(truth = valid$readmitted_30, prob = pen_prob), truth, prob, event_level = 'first')
png(file.path(out, 'validation_roc.png'), width = 1200, height = 1000, res = 150)
plot(1-roc_g$specificity, roc_g$sensitivity, type = 'l', lwd = 2,
     xlab = 'False positive rate', ylab = 'True positive rate', main = 'Validation ROC: logistic models')
lines(1-roc_p$specificity, roc_p$sensitivity, lwd = 2, lty = 3, col = 'firebrick')
abline(0, 1, lty = 2, col = 'grey50')
legend('bottomright', bty = 'n', lwd = 2, lty = c(1, 3), col = c('black', 'firebrick'),
       legend = c(sprintf('Logistic (AUC %.3f)', validation$roc_auc[1]),
                  sprintf('%s (AUC %.3f)', pen_name, validation$roc_auc[3])))
dev.off()

pr <- pr_curve(data.frame(truth = valid$readmitted_30, prob = pen_prob), truth, prob, event_level = 'first')
png(file.path(out, 'validation_pr.png'), width = 1200, height = 1000, res = 150)
plot(pr$recall, pr$precision, type = 'l', lwd = 2, xlab = 'Recall', ylab = 'Precision',
     main = paste('Validation precision-recall curve:', pen_name))
abline(h = mean(valid$readmitted_30 == 'Yes'), lty = 2)
dev.off()

# ============================================================
# 5. FINAL TEST EVALUATION
# ============================================================
# Only enable after the team freezes all model choices.
RUN_FINAL_TEST <- TRUE
if (RUN_FINAL_TEST) {
  test <- readRDS(file.path(data_dir, 'test_processed.rds'))
  stopifnot(identical(names(train), names(test)), !anyNA(test))
  test$readmitted_30 <- factor(test$readmitted_30, levels = c('Yes','No'))
  x_test <- as.matrix(test[, setdiff(names(test), 'readmitted_30')])
  glm_test <- as.numeric(predict(glm_fit, newdata = data.frame(x_test), type = 'response'))
  pen_test <- as.numeric(predict(best_cv, newx = x_test, s = best$lambda_rule, type = 'response'))
  test_metrics <- rbind(metrics(test$readmitted_30, glm_test, 0.5),
                        metrics(test$readmitted_30, glm_test, glm_thr),
                        metrics(test$readmitted_30, pen_test, 0.5),
                        metrics(test$readmitted_30, pen_test, pen_thr))
  test_metrics$model <- rep(c('Logistic regression', paste(pen_name, 'logistic')), each = 2)
  test_metrics$rule <- rep(c('Default 0.5', 'Validation F1 optimized'), 2)
  # Full plain-vs-penalized test table for the report.
  write.csv(test_metrics, file.path(out, 'test_logistic_vs_penalized_metrics.csv'), row.names = FALSE)
  # test_metrics.csv holds only the selected (penalized) model, like the
  # other models, so 08_model_comparison.R shows one logistic row.
  write.csv(test_metrics[3:4, ], file.path(out, 'test_metrics.csv'), row.names = FALSE)
  write.csv(data.frame(truth = test$readmitted_30, prob_glm = glm_test, prob_penalized = pen_test),
            file.path(out, 'test_predictions.csv'), row.names = FALSE)
  print(test_metrics)
}
cat('Logistic regression outputs saved in', out, '\n')
