# Evaluate existing models' predictions. Do not retrain Members A or B.
files <- c("Decision Tree" = file.path(repo, "outputs", "decision_tree_test_predictions.csv"),
           "Naive Bayes" = file.path(repo, "outputs", "naive_bayes_test_predictions.csv"),
           "Random Forest" = file.path(out, "rf_test_predictions.csv"),
           "Logistic Regression" = file.path(repo, "outputs", "Model_1_Logistic_Regression", "predictions.csv"))
status <- data.frame(model = names(files), status = ifelse(file.exists(files),
                           "Available", "Pending predictions"))
write_result(status, "model_status.csv")
validate <- function(path) {
  d <- read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  # Member A exports different column names. Verify BOTH prepared frames before
  # mapping prediction column names; prediction IDs are not present in A's CSV.
  if (identical(basename(path), "predictions.csv")) {
    a_dir <- dirname(path)
    for (split in c("train", "test")) {
      a <- read.csv(file.path(a_dir, paste0(split, "_data.csv")),
                    check.names=FALSE, stringsAsFactors=FALSE)
      b <- if (split == "train") train else test
      stopifnot(nrow(a)==nrow(b), setequal(names(a), names(b)))
      for (col in names(b))
        stopifnot(identical(as.character(a[[col]]), as.character(b[[col]])))
    }
    expected <- c("Actual", "Predicted", make.names(classes))
    stopifnot(identical(names(d), expected))
    names(d) <- c("actual", "predicted", classes)
    d$test_row <- seq_len(nrow(d))
  }
  stopifnot(all(c("test_row", "actual", "predicted", classes) %in% names(d)),
            nrow(d) == nrow(test), !anyNA(d[, c("test_row","actual","predicted",classes)]),
            all(d$test_row == seq_len(nrow(test))),
            identical(d$actual, as.character(test$sideEffects_3class)),
            all(d$predicted %in% classes))
  if ("record_id" %in% names(d))
    stopifnot(identical(as.character(d$record_id), test_ids))
  p <- as.matrix(d[, classes])
  stopifnot(is.numeric(p), all(is.finite(p)), all(p >= 0 & p <= 1),
            all(abs(rowSums(p) - 1) < 1e-6))
  d
}
divide <- function(a, b) ifelse(b == 0, 0, a/b)
auc <- function(y, score) {
  n1 <- sum(y); n0 <- sum(!y)
  if (n1 == 0 || n0 == 0) return(NA_real_)
  (sum(rank(score, ties.method = "average")[y]) - n1*(n1+1)/2)/(n1*n0)
}
evaluate <- function(name, d) {
  cm <- table(Actual = factor(d$actual, levels = classes),
              Predicted = factor(d$predicted, levels = classes))
  tp <- diag(cm); fn <- rowSums(cm)-tp; fp <- colSums(cm)-tp
  tn <- sum(cm)-tp-fn-fp
  per <- data.frame(model = name, class = classes, support = rowSums(cm),
    precision = divide(tp,tp+fp), recall = divide(tp,tp+fn),
    specificity = divide(tn,tn+fp), f1 = divide(2*tp, 2*tp+fp+fn),
    auc_ovr = vapply(classes, function(cl) auc(d$actual == cl, d[[cl]]), numeric(1)),
    row.names = NULL)
  overall <- data.frame(model = name, test_rows = sum(cm), accuracy = sum(tp)/sum(cm),
    macro_precision = mean(per$precision), macro_recall = mean(per$recall),
    macro_f1 = mean(per$f1), macro_specificity = mean(per$specificity),
    macro_auc_ovr = mean(per$auc_ovr), severe_recall = per$recall[3],
    severe_precision = per$precision[3], severe_f1 = per$f1[3])
  long <- as.data.frame(cm, responseName = "count", stringsAsFactors = FALSE)
  long$model <- name
  list(summary = overall, per = per, cm = cm, long = long, predictions = d)
}
available <- files[file.exists(files)]
if (!length(available)) stop("No prediction files available.")
res <- lapply(names(available), function(n) evaluate(n, validate(available[[n]])))
names(res) <- names(available)
metrics <- do.call(rbind, lapply(res, function(x) x$summary))
per <- do.call(rbind, lapply(res, function(x) x$per))
write_result(metrics, "model_comparison.csv")
write_result(per, "per_class_metrics.csv")
write_result(do.call(rbind, lapply(res, function(x) x$long)), "confusion_matrices.csv")
cols <- c("#227C83", "#E19C35", "#546FA8", "#8A5789")[seq_along(res)]
png(file.path(out, "model_comparison.png"), 1600, 850, res = 150)
par(mar = c(9, 4, 4, 2))
m <- t(as.matrix(metrics[,c("accuracy","macro_precision","macro_recall","macro_f1","macro_auc_ovr","severe_recall")]))
barplot(t(m), beside = TRUE, col = cols, ylim = c(0,1.15), las = 2,
  names.arg = c("Accuracy","Precision","Recall","F1","ROC-AUC","Severe recall"),
  ylab = "Score", main = "Available models: shared holdout")
legend("topright", legend=metrics$model, fill=cols, cex=.75, bty="n")
dev.off()
png(file.path(out, "confusion_matrices.png"), 1600, 1300, res = 135)
par(mfrow=c(2, ceiling(length(res)/2)), mar=c(6,7,3,1))
for(n in names(res)) {
  cm <- res[[n]]$cm
  image(1:3, 1:3, t(cm[3:1,]), col=hcl.colors(20,"Blues",rev=TRUE),
        axes=FALSE,xlab="Predicted",ylab="Actual",main=n)
  axis(1,1:3,c("No","Mild/Mod.","Severe/Ext."),las=1,cex.axis=.85)
  axis(2,1:3,rev(c("No","Mild/Mod.","Severe/Ext.")),las=1,cex.axis=.85)
  for(i in 1:3) for(j in 1:3) text(j,4-i,cm[i,j],
      col=if(cm[i,j] > max(cm)*.6) "white" else "black")
}
dev.off()
# Severe-vs-rest ROC supports Member A's comparative narrative.
roc_points <- function(y, p) {
  thresholds <- c(Inf, sort(unique(p), decreasing=TRUE), -Inf)
  data.frame(fpr=vapply(thresholds,function(t)mean(p[!y]>=t),numeric(1)),
             tpr=vapply(thresholds,function(t)mean(p[y]>=t),numeric(1)))
}
png(file.path(out, "severe_roc.png"), 900, 800, res = 130)
plot(c(0,1),c(0,1),type="n",xlab="False positive rate",ylab="True positive rate",
     main="Severe / extreme side effects: one-vs-rest ROC")
abline(0,1,lty=2,col="gray")
for(i in seq_along(res)){
  d <- res[[i]]$predictions
  xy <- roc_points(d$actual==classes[3],d[[classes[3]]])
  lines(xy$fpr,xy$tpr,type="l",col=cols[i],lwd=2)
}
legend("bottomright",legend=paste0(names(res)," (AUC ",
  sprintf("%.3f",vapply(res,function(x)x$per$auc_ovr[3],numeric(1))),")"),
  col=cols,lwd=2,cex=.75,bty="n")
dev.off()
print(metrics, row.names=FALSE); print(status, row.names=FALSE)
writeLines(capture.output(sessionInfo()),file.path(out,"sessionInfo.txt"))
