# ============================================================
# CDS501 ASSIGNMENT 2
# MEMBER A - MODEL 1
# MULTINOMIAL LOGISTIC REGRESSION
# ============================================================

# 1. Load packages

packages <- c("caret", "nnet", "dplyr")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

library(caret)
library(nnet)
library(dplyr)

# 2. Load prepared datasets

prepared <- readRDS(
  "outputs/Model_1_Logistic_Regression/prepared_data.rds"
)

train_data <- prepared$train
test_data  <- prepared$test

# 3. Verify data

str(train_data)
str(test_data)

stopifnot(
  !anyNA(train_data),
  !anyNA(test_data)
)

# 4. Set target reference category

train_data$sideEffects_3class <- relevel(
  train_data$sideEffects_3class,
  ref = "Class 1"
)

test_data$sideEffects_3class <- factor(
  test_data$sideEffects_3class,
  levels = levels(train_data$sideEffects_3class)
)

# 5. Set up 10-fold cross-validation

set.seed(501)

control <- trainControl(
  method = "cv",
  number = 10,
  savePredictions = "final"
)

# 6. Define parameter tuning grid

tuning_grid <- expand.grid(
  decay = c(0, 0.001, 0.01, 0.1, 1)
)

# 7. Train multinomial logistic regression

set.seed(501)

model_1 <- train(
  sideEffects_3class ~ rating + condition + effectiveness,
  data = train_data,
  method = "multinom",
  trControl = control,
  tuneGrid = tuning_grid,
  metric = "Accuracy",
  preProcess = c("center", "scale"),
  trace = FALSE,
  maxit = 500,
  MaxNWts = 10000
)

# 8. Display model results

print(model_1)

cat("\nBEST TUNING PARAMETER:\n")
print(model_1$bestTune)

cat("\nCROSS-VALIDATION RESULTS:\n")
print(model_1$results)

# 9. Predict using testing dataset

predicted_class <- predict(
  model_1,
  newdata = test_data
)

predicted_probability <- predict(
  model_1,
  newdata = test_data,
  type = "prob"
)

# 10. Save model

saveRDS(
  model_1,
  "outputs/Model_1_Logistic_Regression/multinomial_model.rds"
)

# 11. Save predictions

prediction_results <- data.frame(
  Actual = test_data$sideEffects_3class,
  Predicted = predicted_class,
  predicted_probability
)

write.csv(
  prediction_results,
  "outputs/Model_1_Logistic_Regression/predictions.csv",
  row.names = FALSE
)

# 12. Save cross-validation results

write.csv(
  model_1$results,
  "outputs/Model_1_Logistic_Regression/cv_results.csv",
  row.names = FALSE
)

cat("\nMODEL 1 TRAINING COMPLETED SUCCESSFULLY\n")

# ============================================================
# MEMBER A - MODEL 1 EVALUATION
# ============================================================

# 1. Load trained model and test data

model_1 <- readRDS(
  "outputs/Model_1_Logistic_Regression/multinomial_model.rds"
)

prepared <- readRDS(
  "outputs/Model_1_Logistic_Regression/prepared_data.rds"
)

test_data <- prepared$test

# 2. Generate predictions

predicted_class <- predict(
  model_1,
  newdata = test_data
)

predicted_probability <- predict(
  model_1,
  newdata = test_data,
  type = "prob"
)

# 3. Generate confusion matrix

cm <- confusionMatrix(
  data = predicted_class,
  reference = test_data$sideEffects_3class
)

cat("\nCONFUSION MATRIX\n")
print(cm)

# 4. Extract overall metrics

overall_metrics <- cm$overall

cat("\nOVERALL PERFORMANCE\n")

print(
  overall_metrics[c(
    "Accuracy",
    "Kappa"
  )]
)

# 5. Extract class-wise performance

class_metrics <- as.data.frame(cm$byClass)

class_metrics$Class <- rownames(class_metrics)

cat("\nCLASS-WISE PERFORMANCE\n")

print(
  class_metrics[, c(
    "Class",
    "Sensitivity",
    "Specificity",
    "Precision",
    "Recall",
    "F1"
  )]
)

# 6. Calculate macro-average metrics

macro_metrics <- data.frame(
  Metric = c(
    "Macro Precision",
    "Macro Recall",
    "Macro F1"
  ),
  Value = c(
    mean(class_metrics$Precision, na.rm = TRUE),
    mean(class_metrics$Recall, na.rm = TRUE),
    mean(class_metrics$F1, na.rm = TRUE)
  )
)

cat("\nMACRO-AVERAGE METRICS\n")
print(macro_metrics)

# 7. Save confusion matrix

output_folder <- "outputs/Model_1_Logistic_Regression"

write.csv(
  as.data.frame(cm$table),
  file.path(output_folder, "confusion_matrix.csv"),
  row.names = FALSE
)

# 8. Save class-wise metrics

write.csv(
  class_metrics,
  file.path(output_folder, "class_metrics.csv"),
  row.names = FALSE
)

# 9. Save overall metrics

write.csv(
  data.frame(
    Metric = names(overall_metrics),
    Value = as.numeric(overall_metrics)
  ),
  file.path(output_folder, "overall_metrics.csv"),
  row.names = FALSE
)

# 10. Save predictions and probabilities

prediction_results <- data.frame(
  Actual = test_data$sideEffects_3class,
  Predicted = predicted_class,
  predicted_probability
)

write.csv(
  prediction_results,
  file.path(output_folder, "predictions.csv"),
  row.names = FALSE
)

cat("\nMODEL 1 EVALUATION COMPLETED\n")
# ============================================================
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
