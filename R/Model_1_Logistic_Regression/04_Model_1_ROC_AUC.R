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

# 3. Define class labels

class_levels <- c(
  "Class 1: No Side Effects",
  "Class 2: Mild + Moderate Side Effects",
  "Class 3: Severe + Extremely Severe Side Effects"
)

actual <- factor(
  test_data$sideEffects_3class,
  levels = class_levels
)

# 4. Generate predicted probabilities

probabilities <- predict(
  model_1,
  newdata = test_data,
  type = "prob"
)

# 5. Calculate One-vs-Rest ROC curves

roc_class1 <- roc(
  response = as.integer(actual == class_levels[1]),
  predictor = probabilities[, class_levels[1]],
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

roc_class2 <- roc(
  response = as.integer(actual == class_levels[2]),
  predictor = probabilities[, class_levels[2]],
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

roc_class3 <- roc(
  response = as.integer(actual == class_levels[3]),
  predictor = probabilities[, class_levels[3]],
  levels = c(0, 1),
  direction = "<",
  quiet = TRUE
)

# 6. Calculate AUC

auc_class1 <- as.numeric(auc(roc_class1))
auc_class2 <- as.numeric(auc(roc_class2))
auc_class3 <- as.numeric(auc(roc_class3))

macro_auc <- mean(
  c(auc_class1, auc_class2, auc_class3)
)

# 7. Display AUC results

auc_results <- data.frame(
  Class = c(
    class_levels,
    "Macro Average"
  ),
  AUC = c(
    auc_class1,
    auc_class2,
    auc_class3,
    macro_auc
  )
)

cat("\nMODEL 1 AUC RESULTS\n")
print(auc_results)

# 8. Plot ROC curves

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

# 9. Save AUC results

write.csv(
  auc_results,
  file.path(output_folder, "AUC_Results.csv"),
  row.names = FALSE
)

cat("\nROC AND AUC ANALYSIS COMPLETED\n")