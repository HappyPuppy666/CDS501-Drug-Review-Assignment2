# Member C: Random Forest only. No other models are fitted.
if (!requireNamespace("ranger", quietly = TRUE)) stop("Install ranger first.")
set.seed(501)
k <- 5L
fold <- integer(nrow(raw_train))
for (cl in classes) {
  idx <- which(raw_train$sideEffects_3class == cl)
  fold[sample(idx)] <- rep(seq_len(k), length.out = length(idx))
}
stopifnot(all(fold %in% seq_len(k)))
macro_f1 <- function(actual, pred) {
  cm <- table(factor(actual, levels = classes), factor(pred, levels = classes))
  denom <- rowSums(cm) + colSums(cm)
  mean(ifelse(denom == 0, 0, 2 * diag(cm) / denom))
}
predict_prob <- function(model, frame) {
  p <- predict(model, data = frame[, features, drop = FALSE])$predictions
  stopifnot(all(classes %in% colnames(p)))
  p[, classes, drop = FALSE]
}
pick_class <- function(p) classes[max.col(p, ties.method = "first")]
grid <- expand.grid(num.trees = c(150L, 300L), mtry = c(1L, 2L, 3L),
                    min.node.size = c(2L, 5L))
cv <- vector("list", nrow(grid) * k)
j <- 0L
for (i in seq_len(nrow(grid))) {
  for (f in seq_len(k)) {
    # Relearn rare condition handling within each fold, using no holdout rows.
    pair <- prepare_pair(raw_train[fold != f, ], raw_train[fold == f, ])
    set.seed(501 + f)
    rf <- ranger::ranger(sideEffects_3class ~ rating + condition + effectiveness,
      data = pair$train, probability = TRUE, num.trees = grid$num.trees[i],
      mtry = grid$mtry[i], min.node.size = grid$min.node.size[i],
      respect.unordered.factors = "order", num.threads = 1L, seed = 501 + f)
    p <- predict_prob(rf, pair$test)
    pred <- pick_class(p)
    j <- j + 1L
    cv[[j]] <- data.frame(grid[i, ], fold = f,
        accuracy = mean(pred == as.character(pair$test$sideEffects_3class)),
        macro_f1 = macro_f1(pair$test$sideEffects_3class, pred))
  }
}
cv <- do.call(rbind, cv)
write_result(cv, "rf_cv_folds.csv")
cv_summary <- do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
  a <- cv[cv$num.trees == grid$num.trees[i] & cv$mtry == grid$mtry[i] &
            cv$min.node.size == grid$min.node.size[i], ]
  data.frame(grid[i, ], mean_accuracy = mean(a$accuracy),
             mean_macro_f1 = mean(a$macro_f1), sd_macro_f1 = sd(a$macro_f1))
}))
cv_summary <- cv_summary[order(-cv_summary$mean_macro_f1, -cv_summary$mean_accuracy,
                               cv_summary$num.trees, cv_summary$mtry,
                               cv_summary$min.node.size), ]
write_result(cv_summary, "rf_cv_results.csv")
best <- cv_summary[1, ]; write_result(best, "rf_best_parameters.csv")
set.seed(501)
random_forest <- ranger::ranger(sideEffects_3class ~ rating + condition + effectiveness,
  data = train, probability = TRUE, num.trees = best$num.trees, mtry = best$mtry,
  min.node.size = best$min.node.size, respect.unordered.factors = "order",
  importance = "permutation", num.threads = 1L, seed = 501)
saveRDS(list(model = random_forest, condition_known = full$known,
             effectiveness_levels = full$effectiveness, classes = classes,
             features = features, parameters = best), file.path(out, "random_forest.rds"))
p <- predict_prob(random_forest, test)
predictions <- data.frame(test_row = seq_len(nrow(test)), record_id = test_ids,
  actual = as.character(test$sideEffects_3class), predicted = pick_class(p),
  p, check.names = FALSE)
write_result(predictions, "rf_test_predictions.csv")
imp <- sort(random_forest$variable.importance, decreasing = TRUE)
write_result(data.frame(feature = names(imp), importance = unname(imp)),
             "rf_feature_importance.csv")
png(file.path(out, "rf_feature_importance.png"), 1100, 650, res = 125)
par(mar = c(5, 8, 4, 2))
barplot(rev(imp), horiz = TRUE, las = 1, col = "#227C83",
        xlab = "Permutation importance", main = "Random Forest feature importance")
dev.off()
png(file.path(out, "rf_cv_tuning.png"), 1200, 700, res = 125)
par(mar = c(9, 5, 4, 1))
barplot(cv_summary$mean_macro_f1, names.arg = paste(cv_summary$num.trees,
  cv_summary$mtry, cv_summary$min.node.size, sep = "/"), las = 2,
  col = c("#227C83", rep("#A4B9C4", nrow(cv_summary)-1)),
  ylab = "Mean CV macro F1", ylim = c(0, 1),
  main = "5-fold tuning: trees / mtry / minimum node size")
dev.off()
print(best)
