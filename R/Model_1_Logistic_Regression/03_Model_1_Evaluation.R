# ============================================================
# CDS501 ASSIGNMENT 2
# MEMBER A - MODEL 1 EVALUATION
# ============================================================

library(caret)
library(dplyr)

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
  data = factor(
    predicted_class,
    levels = levels(test_data$sideEffects_3class)
  ),
  reference = test_data$sideEffects_3class
)

cat("\nCONFUSION MATRIX\n")
print(cm)

# 4. Extract overall metrics

overall_metrics <- cm$overall

cat("\nOVERALL PERFORMANCE\n")

print(
  overall_metrics[c("Accuracy", "Kappa")]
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

# 7. Save evaluation results

output_folder <- "outputs/Model_1_Logistic_Regression"

write.csv(
  as.data.frame(cm$table),
  file.path(output_folder, "confusion_matrix.csv"),
  row.names = FALSE
)

write.csv(
  class_metrics,
  file.path(output_folder, "class_metrics.csv"),
  row.names = FALSE
)

write.csv(
  data.frame(
    Metric = names(overall_metrics),
    Value = as.numeric(overall_metrics)
  ),
  file.path(output_folder, "overall_metrics.csv"),
  row.names = FALSE
)

write.csv(
  macro_metrics,
  file.path(output_folder, "macro_metrics.csv"),
  row.names = FALSE
)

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