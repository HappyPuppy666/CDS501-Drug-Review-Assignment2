# 02_train_models.R
# Fit, prune, and evaluate Member B's Decision Tree model.
# This script reads only the prepared RDS objects; it never resplits the data.

if (!requireNamespace("rpart", quietly = TRUE)) {
  stop("Package 'rpart' is required. Install it in RStudio before running this script.")
}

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
  # Supports running the script line by line from the project root or R folder.
  candidates <- normalizePath(c(getwd(), file.path(getwd(), "..")),
                              winslash = "/", mustWork = TRUE)
  has_inputs <- file.exists(file.path(candidates, "outputs", "modeling_train.rds")) &
    file.exists(file.path(candidates, "outputs", "modeling_test.rds"))
  if (!any(has_inputs)) {
    stop("Could not locate the project root containing the prepared RDS files. ",
         "Open the project in RStudio or source R/02_train_models.R from the project folder.")
  }
  project_dir <- candidates[which(has_inputs)[[1]]]
}

output_dir <- file.path(project_dir, "outputs")
train_file <- file.path(output_dir, "modeling_train.rds")
test_file <- file.path(output_dir, "modeling_test.rds")
if (!file.exists(train_file) || !file.exists(test_file)) {
  stop("Prepared training and testing RDS files are required in outputs/.")
}

# Load the prepared objects without changing row assignments or target levels.
train <- readRDS(train_file)
test <- readRDS(test_file)
required_columns <- c("sideEffects_3class", "rating", "condition", "effectiveness")
if (!identical(names(train), required_columns) || !identical(names(test), required_columns)) {
  stop("Prepared RDS files must contain exactly the target and three approved predictors.")
}
if (anyNA(train) || anyNA(test)) stop("Missing values found in prepared model data.")
if (!is.factor(train$sideEffects_3class) || !is.factor(test$sideEffects_3class)) {
  stop("sideEffects_3class must be a factor in both prepared RDS files.")
}
if (!identical(levels(train$sideEffects_3class), levels(test$sideEffects_3class)) ||
    length(levels(train$sideEffects_3class)) != 3L) {
  stop("Training and testing target factors must have the same three class levels.")
}
if (!is.factor(train$condition) || !is.factor(test$condition) ||
    !identical(levels(train$condition), levels(test$condition))) {
  stop("Condition must be a factor with identical training/testing levels.")
}
if (!is.factor(train$effectiveness) || !is.factor(test$effectiveness) ||
    !identical(levels(train$effectiveness), levels(test$effectiveness))) {
  stop("Effectiveness must be a factor with identical training/testing levels.")
}
if (!is.numeric(train$rating) || !is.numeric(test$rating)) {
  stop("rating must be numeric in both prepared data objects.")
}

# rpart uses exhaustive categorical split searches for a three-class response.
# The prepared condition factor has many levels, so collapse it for this model
# to the nine most common non-Other training conditions plus __OTHER__. The
# ranking uses training predictors only; test rows receive the same mapping.
# This keeps condition as the predictor while making the search tractable.
max_common_conditions <- 9L
other_label <- "__OTHER__"
if (!other_label %in% levels(train$condition)) {
  stop("Expected the prepared __OTHER__ condition level.")
}
training_condition_counts <- sort(table(as.character(train$condition)), decreasing = TRUE)
training_condition_counts <- training_condition_counts[names(training_condition_counts) != other_label]
kept_conditions <- head(names(training_condition_counts), max_common_conditions)
condition_mapping <- data.frame(
  original_condition = levels(train$condition),
  tree_condition = ifelse(levels(train$condition) %in% kept_conditions,
                          levels(train$condition), other_label),
  stringsAsFactors = FALSE
)
map_condition <- function(x) {
  values <- as.character(x)
  values[!values %in% kept_conditions] <- other_label
  factor(values, levels = c(sort(kept_conditions), other_label))
}
train$condition <- map_condition(train$condition)
test$condition <- map_condition(test$condition)
if (anyNA(train$condition) || anyNA(test$condition)) {
  stop("Condition mapping produced missing values.")
}

# rpart's internal 10-fold cross-validation is used only to choose complexity.
# This seed controls those CV folds; the approved Train/Test assignments stay fixed.
set.seed(501)
unpruned_tree <- rpart::rpart(
  sideEffects_3class ~ rating + condition + effectiveness,
  data = train,
  method = "class",
  parms = list(split = "gini"),
  control = rpart::rpart.control(
    cp = 0,
    xval = 10,
    minsplit = 20,
    minbucket = 7,
    maxdepth = 30,
    maxcompete = 0,
    maxsurrogate = 0,
    usesurrogate = 0
  )
)

# Apply the one-standard-error pruning rule using training-only CV results:
# find minimum xerror, retain rows within one xstd of it, then choose the
# largest CP (the simplest tree among those statistically close to the minimum).
cp_table <- as.data.frame(unpruned_tree$cptable)
if (!all(c("CP", "nsplit", "xerror", "xstd") %in% names(cp_table))) {
  stop("Unexpected rpart complexity table; CP, nsplit, xerror, and xstd are required.")
}
min_error_row <- which.min(cp_table$xerror)
minimum_xerror <- cp_table$xerror[[min_error_row]]
minimum_xstd <- cp_table$xstd[[min_error_row]]
one_se_threshold <- minimum_xerror + minimum_xstd
eligible_rows <- which(cp_table$xerror <= one_se_threshold)
selected_row <- eligible_rows[which.max(cp_table$CP[eligible_rows])]
selected_cp <- cp_table$CP[[selected_row]]
pruned_tree <- rpart::prune(unpruned_tree, cp = selected_cp)

# Evaluate the selected tree once on the supplied test data.
class_levels <- levels(train$sideEffects_3class)
predicted_class <- predict(pruned_tree, newdata = test, type = "class")
predicted_class <- factor(predicted_class, levels = class_levels)
predicted_prob <- predict(pruned_tree, newdata = test, type = "prob")
confusion <- table(
  Actual = factor(test$sideEffects_3class, levels = class_levels),
  Predicted = factor(predicted_class, levels = class_levels)
)

safe_divide <- function(numerator, denominator) {
  if (denominator == 0) NA_real_ else numerator / denominator
}
class_metrics <- do.call(rbind, lapply(seq_along(class_levels), function(i) {
  tp <- confusion[i, i]
  fn <- sum(confusion[i, ]) - tp
  fp <- sum(confusion[, i]) - tp
  tn <- sum(confusion) - tp - fn - fp
  precision <- safe_divide(tp, tp + fp)
  recall <- safe_divide(tp, tp + fn)
  specificity <- safe_divide(tn, tn + fp)
  data.frame(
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
overall_metrics <- data.frame(
  metric = c("accuracy", "macro_precision", "macro_recall", "macro_specificity", "macro_f1"),
  value = c(
    sum(diag(confusion)) / sum(confusion),
    mean(class_metrics$precision, na.rm = TRUE),
    mean(class_metrics$recall, na.rm = TRUE),
    mean(class_metrics$specificity, na.rm = TRUE),
    mean(class_metrics$f1, na.rm = TRUE)
  )
)

# Store model, full pruning trace, selected pruning decision, and test outputs.
pruning_summary <- data.frame(
  rule = "one-standard-error rule using 10-fold training CV xerror",
  min_xerror = minimum_xerror,
  xstd_at_minimum = minimum_xstd,
  one_se_threshold = one_se_threshold,
  selected_cp = selected_cp,
  selected_nsplit = cp_table$nsplit[[selected_row]],
  min_xerror_cp = cp_table$CP[[min_error_row]],
  min_xerror_nsplit = cp_table$nsplit[[min_error_row]],
  stringsAsFactors = FALSE
)
predictions <- data.frame(
  test_row = seq_len(nrow(test)),
  actual = as.character(test$sideEffects_3class),
  predicted = as.character(predicted_class),
  predicted_prob,
  check.names = FALSE
)

saveRDS(pruned_tree, file.path(output_dir, "decision_tree_pruned.rds"))
saveRDS(unpruned_tree, file.path(output_dir, "decision_tree_unpruned.rds"))
utils::write.csv(cp_table, file.path(output_dir, "decision_tree_cp_table.csv"),
                 row.names = FALSE)
utils::write.csv(pruning_summary, file.path(output_dir, "decision_tree_pruning_summary.csv"),
                 row.names = FALSE)
utils::write.csv(condition_mapping,
                 file.path(output_dir, "decision_tree_condition_mapping.csv"),
                 row.names = FALSE)
utils::write.csv(as.data.frame.matrix(confusion),
                 file.path(output_dir, "decision_tree_confusion_matrix.csv"),
                 row.names = TRUE)
utils::write.csv(class_metrics, file.path(output_dir, "decision_tree_class_metrics.csv"),
                 row.names = FALSE)
utils::write.csv(overall_metrics, file.path(output_dir, "decision_tree_overall_metrics.csv"),
                 row.names = FALSE)
utils::write.csv(predictions, file.path(output_dir, "decision_tree_test_predictions.csv"),
                 row.names = FALSE)
writeLines(capture.output(print(pruned_tree)),
           file.path(output_dir, "decision_tree_pruned_summary.txt"))

cat("Decision Tree training and test evaluation complete.\n")
cat("Training rows:", nrow(train), " Test rows:", nrow(test), "\n")
cat("Pruning rule: one-standard-error rule on training-only 10-fold CV xerror.\n")
cat("Selected CP:", selected_cp, "; selected splits:", cp_table$nsplit[[selected_row]], "\n")
cat("Test confusion matrix (rows = actual, columns = predicted):\n")
print(confusion)
cat("Overall test metrics:\n")
print(overall_metrics, row.names = FALSE)
cat("Per-class test metrics:\n")
print(class_metrics, row.names = FALSE)
