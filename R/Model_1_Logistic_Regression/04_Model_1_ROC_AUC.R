# ============================================================
# CDS501 ASSIGNMENT 2
# MEMBER A - MODEL 1
# MULTICLASS ROC CURVE AND AUC
# ============================================================

# 1. Load package

if (!requireNamespace("pROC", quietly = TRUE)) {
  install.packages("pROC")
}

library(pROC)

# 2. Load saved model and test data

model_1 <- readRDS(
  "outputs/Model_1_Logistic_Regression/multinomial_model.rds"
)

prepared <- readRDS(
  "outputs/Model_1_Logistic_Regression/prepared_data.rds"
)

test_data <- prepared$test

# 3. Generate predicted probabilities

probabilities <- predict(
  model_1,
  newdata = test_data,
  type = "prob"
)

actual <- test_data$sideEffects_3class

# 4. Calculate One-vs-Rest ROC curves

roc_class1 <- roc(
  response = as.integer(actual == "Class 1"),
  predictor = probabilities[, "Class 1"],
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

roc_class2 <- roc(
  response = as.integer(actual == "Class 2"),
  predictor = probabilities[, "Class 2"],
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

roc_class3 <- roc(
  response = as.integer(actual == "Class 3"),
  predictor = probabilities[, "Class 3"],
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

# 5. Calculate AUC

auc_class1 <- as.numeric(auc(roc_class1))
auc_class2 <- as.numeric(auc(roc_class2))
auc_class3 <- as.numeric(auc(roc_class3))

macro_auc <- mean(
  c(auc_class1, auc_class2, auc_class3)
)

# 6. Display AUC results

auc_results <- data.frame(
  Class = c("Class 1", "Class 2", "Class 3",
            "Macro Average"),
  AUC = c(
    auc_class1,
    auc_class2,
    auc_class3,
    macro_auc
  )
)

cat("\nMODEL 1 AUC RESULTS\n")
print(auc_results)

# 7. Plot comparative ROC curves

output_folder <- "outputs/Model_1_Logistic_Regression"

png(
  file.path(output_folder, "ROC_Curve.png"),
  width = 1200,
  height = 900,
  res = 120
)

plot(
  roc_class1,
  col = "blue",
  lwd = 2,
  main = "Multinomial Logistic Regression - ROC Curves"
)

plot(
  roc_class2,
  col = "red",
  lwd = 2,
  add = TRUE
)

plot(
  roc_class3,
  col = "darkgreen",
  lwd = 2,
  add = TRUE
)

abline(
  a = 1,
  b = -1,
  lty = 2,
  col = "grey"
)

legend(
  "bottomright",
  legend = c(
    paste("Class 1 AUC:", round(auc_class1, 4)),
    paste("Class 2 AUC:", round(auc_class2, 4)),
    paste("Class 3 AUC:", round(auc_class3, 4))
  ),
  col = c("blue", "red", "darkgreen"),
  lwd = 2
)

dev.off()

# 8. Save AUC results

write.csv(
  auc_results,
  file.path(output_folder, "AUC_Results.csv"),
  row.names = FALSE
)

cat("\nROC AND AUC ANALYSIS COMPLETED\n")