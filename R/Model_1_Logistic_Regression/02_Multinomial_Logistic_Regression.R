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
test_data <- prepared$test

# 3. Define target class levels

class_levels <- c(
  "Class 1: No Side Effects",
  "Class 2: Mild + Moderate Side Effects",
  "Class 3: Severe + Extremely Severe Side Effects"
)

train_data$sideEffects_3class <- factor(
  train_data$sideEffects_3class,
  levels = class_levels
)

test_data$sideEffects_3class <- factor(
  test_data$sideEffects_3class,
  levels = class_levels
)

# 4. Verify data

stopifnot(
  nrow(train_data) == 3107,
  nrow(test_data) == 1036,
  !anyNA(train_data),
  !anyNA(test_data),
  identical(levels(train_data$sideEffects_3class), class_levels),
  identical(levels(test_data$sideEffects_3class), class_levels)
)

cat("Training records:", nrow(train_data), "\n")
cat("Testing records:", nrow(test_data), "\n")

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

cat("\nMODEL 1 RESULTS\n")
print(model_1)

cat("\nBEST TUNING PARAMETER\n")
print(model_1$bestTune)

cat("\nCROSS-VALIDATION RESULTS\n")
print(model_1$results)

# 9. Generate test predictions

predicted_class <- predict(
  model_1,
  newdata = test_data
)

predicted_probability <- predict(
  model_1,
  newdata = test_data,
  type = "prob"
)

# 10. Save trained model

output_folder <- "outputs/Model_1_Logistic_Regression"

saveRDS(
  model_1,
  file.path(output_folder, "multinomial_model.rds")
)

# 11. Save predictions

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

# 12. Save cross-validation results

write.csv(
  model_1$results,
  file.path(output_folder, "cv_results.csv"),
  row.names = FALSE
)

cat("\nMODEL 1 TRAINING COMPLETED SUCCESSFULLY\n")
