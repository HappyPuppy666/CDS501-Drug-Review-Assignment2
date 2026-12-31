# 03_evaluation.R
# Recalculate and compare Member B's saved Decision Tree and Naive Bayes results.
# This is evaluation only: it does not train models or create a data split.
# Script roles: 01_modeling_prep.R prepares data; 02_train_models.R trains the
# Decision Tree; 02_train_naive_bayes.R trains Naive Bayes; this script evaluates.

# Resolve the project root from this script path (Rscript or RStudio Source).
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
script_path <- if (length(file_arg)) sub("^--file=", "", file_arg[[1]]) else NA_character_
if (is.na(script_path)) {
  source_paths <- vapply(sys.frames(), function(frame) {
    path <- frame$ofile
    if (is.null(path) || !length(path)) NA_character_ else as.character(path[[1]])
  }, FUN.VALUE = character(1))
  source_paths <- source_paths[!is.na(source_paths)]
  if (length(source_paths)) script_path <- tail(source_paths, 1L)
}

if (!is.na(script_path)) {
  script_dir <- dirname(normalizePath(script_path, mustWork = TRUE))
  project_dir <- normalizePath(file.path(script_dir, ".."), mustWork = TRUE)
} else {
  candidates <- normalizePath(c(getwd(), file.path(getwd(), "..")),
                              winslash = "/", mustWork = TRUE)
  has_inputs <- file.exists(file.path(candidates, "outputs", "decision_tree_test_predictions.csv")) &
    file.exists(file.path(candidates, "outputs", "naive_bayes_test_predictions.csv"))
  if (!any(has_inputs)) {
    stop("Could not locate the project root containing both saved prediction files. ",
         "Open the project in RStudio or source R/03_evaluation.R from the project folder.")
  }
  project_dir <- candidates[which(has_inputs)[[1]]]
}

output_dir <- file.path(project_dir, "outputs")
decision_tree_file <- file.path(output_dir, "decision_tree_test_predictions.csv")
naive_bayes_file <- file.path(output_dir, "naive_bayes_test_predictions.csv")
test_file <- file.path(output_dir, "modeling_test.rds")
required_files <- c(decision_tree_file, naive_bayes_file, test_file)
missing_files <- required_files[!file.exists(required_files)]
if (length(missing_files)) stop("Required saved file(s) are missing: ",
                                paste(missing_files, collapse = "; "))

# Read predictions and the prepared test target to verify both models were
# evaluated on the exact same rows in the original test order.
decision_tree_predictions <- utils::read.csv(decision_tree_file,
                                              check.names = FALSE,
                                              stringsAsFactors = FALSE)
naive_bayes_predictions <- utils::read.csv(naive_bayes_file,
                                            check.names = FALSE,
                                            stringsAsFactors = FALSE)
test <- readRDS(test_file)
class_levels <- levels(test$sideEffects_3class)
required_prediction_columns <- c("test_row", "actual", "predicted", class_levels)
for (prediction_data in list(decision_tree_predictions, naive_bayes_predictions)) {
  if (!all(required_prediction_columns %in% names(prediction_data))) {
    stop("Each saved prediction file must contain test_row, actual, predicted, and ",
         "one probability column per target class.")
  }
  if (nrow(prediction_data) != nrow(test)) {
    stop("Prediction row count does not match the prepared test RDS row count.")
  }
  if (anyNA(prediction_data$test_row) ||
      !identical(as.integer(prediction_data$test_row), seq_len(nrow(test)))) {
    stop("Prediction test_row values are missing, duplicated, or out of order.")
  }
  if (!identical(prediction_data$actual, as.character(test$sideEffects_3class))) {
    stop("Saved prediction actual labels do not match the prepared test RDS.")
  }
  if (any(!prediction_data$predicted %in% class_levels)) {
    stop("Saved predictions contain a class outside the fixed target levels.")
  }
}

if (!identical(decision_tree_predictions$actual, naive_bayes_predictions$actual) ||
    !identical(decision_tree_predictions$test_row, naive_bayes_predictions$test_row)) {
  stop("Decision Tree and Naive Bayes predictions do not align to the same test rows.")
}

# Use the same one-vs-rest definitions for both models:
# precision = TP/(TP+FP), recall = TP/(TP+FN), specificity = TN/(TN+FP),
# F1 = 2*precision*recall/(precision+recall); macro metrics average classes.
safe_divide <- function(numerator, denominator) {
  if (denominator == 0) NA_real_ else numerator / denominator
}
evaluate_predictions <- function(model_name, prediction_data) {
  confusion <- table(
    Actual = factor(prediction_data$actual, levels = class_levels),
    Predicted = factor(prediction_data$predicted, levels = class_levels)
  )
  per_class <- do.call(rbind, lapply(seq_along(class_levels), function(i) {
    tp <- confusion[i, i]
    fn <- sum(confusion[i, ]) - tp
    fp <- sum(confusion[, i]) - tp
    tn <- sum(confusion) - tp - fn - fp
    precision <- safe_divide(tp, tp + fp)
    recall <- safe_divide(tp, tp + fn)
    specificity <- safe_divide(tn, tn + fp)
    data.frame(
      model = model_name,
      class = class_levels[[i]],
      support = sum(confusion[i, ]),
      precision = precision,
      recall = recall,
      specificity = specificity,
      f1 = safe_divide(2 * precision * recall, precision + recall),
      row.names = NULL,
      check.names = FALSE
    )
  }))
  summary <- data.frame(
    model = model_name,
    test_rows = sum(confusion),
    accuracy = sum(diag(confusion)) / sum(confusion),
    macro_precision = mean(per_class$precision, na.rm = TRUE),
    macro_recall = mean(per_class$recall, na.rm = TRUE),
    macro_f1 = mean(per_class$f1, na.rm = TRUE),
    macro_specificity = mean(per_class$specificity, na.rm = TRUE),
    row.names = NULL,
    check.names = FALSE
  )
  confusion_long <- as.data.frame(confusion, responseName = "count",
                                  stringsAsFactors = FALSE)
  confusion_long$model <- model_name
  confusion_long <- confusion_long[c("model", "Actual", "Predicted", "count")]
  list(summary = summary, per_class = per_class, confusion = confusion,
       confusion_long = confusion_long)
}

decision_tree_result <- evaluate_predictions("Decision Tree", decision_tree_predictions)
naive_bayes_result <- evaluate_predictions("Naive Bayes", naive_bayes_predictions)
comparison_summary <- rbind(decision_tree_result$summary, naive_bayes_result$summary)
per_class_comparison <- rbind(decision_tree_result$per_class, naive_bayes_result$per_class)
confusion_comparison <- rbind(decision_tree_result$confusion_long,
                              naive_bayes_result$confusion_long)

# Save evaluation-only outputs under new names; prior model outputs are untouched.
utils::write.csv(comparison_summary,
                 file.path(output_dir, "model_comparison_summary.csv"), row.names = FALSE)
utils::write.csv(per_class_comparison,
                 file.path(output_dir, "model_comparison_per_class.csv"), row.names = FALSE)
utils::write.csv(confusion_comparison,
                 file.path(output_dir, "model_comparison_confusion_matrices.csv"),
                 row.names = FALSE)
writeLines(capture.output({
  cat("Member B model evaluation comparison\n")
  cat("Source: saved test predictions; no models retrained and no split created.\n")
  cat("Test rows:", nrow(test), "\n\n")
  cat("Summary metrics:\n")
  print(comparison_summary, row.names = FALSE)
  cat("\nPer-class metrics:\n")
  print(per_class_comparison, row.names = FALSE)
  cat("\nDecision Tree confusion matrix (rows = actual, columns = predicted):\n")
  print(decision_tree_result$confusion)
  cat("\nNaive Bayes confusion matrix (rows = actual, columns = predicted):\n")
  print(naive_bayes_result$confusion)
}), file.path(output_dir, "model_comparison_summary.txt"))

cat("Evaluation comparison complete; no models were retrained.\n")
cat("Summary metrics:\n")
print(comparison_summary, row.names = FALSE)
cat("Per-class metrics:\n")
print(per_class_comparison, row.names = FALSE)
