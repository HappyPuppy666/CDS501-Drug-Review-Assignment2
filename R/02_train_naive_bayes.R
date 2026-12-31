# 02_train_naive_bayes.R
# Fit and evaluate Member B's Naive Bayes classifier using prepared RDS files.
# This is a separate script so Decision Tree results remain untouched.
# No train/test split is created here.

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
         "Open the project in RStudio or source R/02_train_naive_bayes.R from the project folder.")
  }
  project_dir <- candidates[which(has_inputs)[[1]]]
}

output_dir <- file.path(project_dir, "outputs")
train_file <- file.path(output_dir, "modeling_train.rds")
test_file <- file.path(output_dir, "modeling_test.rds")
if (!file.exists(train_file) || !file.exists(test_file)) {
  stop("Prepared training and testing RDS files are required in outputs/.")
}

# Load the prepared objects; retain their exact rows and pre-learned factor levels.
train <- readRDS(train_file)
test <- readRDS(test_file)
required_columns <- c("sideEffects_3class", "rating", "condition", "effectiveness")
if (!identical(names(train), required_columns) || !identical(names(test), required_columns)) {
  stop("Prepared RDS files must contain exactly the target and three approved predictors.")
}
if (anyNA(train) || anyNA(test)) stop("Missing values found in prepared model data.")
if (!is.factor(train$sideEffects_3class) || !is.factor(test$sideEffects_3class) ||
    !identical(levels(train$sideEffects_3class), levels(test$sideEffects_3class)) ||
    length(levels(train$sideEffects_3class)) != 3L) {
  stop("Target must be a three-class factor with identical levels in train and test.")
}
for (feature in c("condition", "effectiveness")) {
  if (!is.factor(train[[feature]]) || !is.factor(test[[feature]]) ||
      !identical(levels(train[[feature]]), levels(test[[feature]]))) {
    stop(feature, " must be a factor with identical training/testing levels.")
  }
}
if (!is.numeric(train$rating) || !is.numeric(test$rating)) {
  stop("rating must be numeric in both prepared data objects.")
}

class_levels <- levels(train$sideEffects_3class)
categorical_features <- c("condition", "effectiveness")
laplace_alpha <- 1

# Estimate class priors from training labels only. For each categorical
# predictor, estimate P(level | class) with add-one (Laplace) smoothing.
class_counts <- table(factor(train$sideEffects_3class, levels = class_levels))
class_priors <- class_counts / sum(class_counts)
categorical_probabilities <- setNames(vector("list", length(categorical_features)),
                                      categorical_features)
for (feature in categorical_features) {
  feature_levels <- levels(train[[feature]])
  counts <- table(
    factor(train[[feature]], levels = feature_levels),
    factor(train$sideEffects_3class, levels = class_levels)
  )
  denominators <- colSums(counts) + laplace_alpha * nrow(counts)
  probabilities <- sweep(counts + laplace_alpha, 2L, denominators, "/")
  categorical_probabilities[[feature]] <- probabilities
}

# Treat rating as numeric and estimate a Gaussian distribution per class.
# All estimates below use training rows only.
rating_mean <- setNames(vapply(class_levels, function(cl) {
  mean(train$rating[train$sideEffects_3class == cl])
}, numeric(1)), class_levels)
rating_sd <- setNames(vapply(class_levels, function(cl) {
  stats::sd(train$rating[train$sideEffects_3class == cl])
}, numeric(1)), class_levels)
if (any(!is.finite(rating_sd)) || any(rating_sd <= 0)) {
  stop("Could not estimate a positive Gaussian standard deviation for every class.")
}

# Compute log posterior scores so small likelihoods do not underflow.
log_scores <- matrix(NA_real_, nrow = nrow(test), ncol = length(class_levels),
                     dimnames = list(NULL, class_levels))
for (j in seq_along(class_levels)) {
  cl <- class_levels[[j]]
  scores <- rep(log(class_priors[[cl]]), nrow(test))
  scores <- scores + stats::dnorm(test$rating, mean = rating_mean[[cl]],
                                  sd = rating_sd[[cl]], log = TRUE)
  for (feature in categorical_features) {
    likelihood <- categorical_probabilities[[feature]]
    row_index <- match(as.character(test[[feature]]), rownames(likelihood))
    if (anyNA(row_index)) stop("Unseen test level after prepared encoding for ", feature, ".")
    scores <- scores + log(likelihood[cbind(row_index, rep(j, nrow(test)))])
  }
  log_scores[, j] <- scores
}

# Convert log scores to normalized posterior probabilities and choose the
# highest-posterior class. Ties use the first level in the fixed target factor.
row_max <- apply(log_scores, 1L, max)
posterior <- exp(log_scores - row_max)
posterior <- posterior / rowSums(posterior)
colnames(posterior) <- class_levels
predicted_class <- factor(class_levels[max.col(posterior, ties.method = "first")],
                          levels = class_levels)

# Evaluate on the same held-out test RDS used by the Decision Tree.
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

# Store the fitted Naive Bayes parameter estimates as a reusable R object.
naive_bayes_model <- list(
  model_type = "mixed-feature Naive Bayes",
  target = "sideEffects_3class",
  predictors = c("rating", "condition", "effectiveness"),
  class_levels = class_levels,
  class_priors = class_priors,
  rating_mean = rating_mean,
  rating_sd = rating_sd,
  categorical_features = categorical_features,
  categorical_levels = lapply(categorical_features, function(x) levels(train[[x]])),
  categorical_probabilities = categorical_probabilities,
  laplace_alpha = laplace_alpha,
  train_rows = nrow(train),
  test_rows = nrow(test),
  test_row_count = nrow(test),
  assumptions = c("predictors conditionally independent given target class",
                  "rating is Gaussian within each target class",
                  "categorical likelihoods use add-one Laplace smoothing")
)
predictions <- data.frame(
  test_row = seq_len(nrow(test)),
  actual = as.character(test$sideEffects_3class),
  predicted = as.character(predicted_class),
  posterior,
  check.names = FALSE
)

saveRDS(naive_bayes_model, file.path(output_dir, "naive_bayes_model.rds"))
utils::write.csv(as.data.frame.matrix(confusion),
                 file.path(output_dir, "naive_bayes_confusion_matrix.csv"),
                 row.names = TRUE)
utils::write.csv(class_metrics, file.path(output_dir, "naive_bayes_class_metrics.csv"),
                 row.names = FALSE)
utils::write.csv(overall_metrics, file.path(output_dir, "naive_bayes_overall_metrics.csv"),
                 row.names = FALSE)
utils::write.csv(predictions, file.path(output_dir, "naive_bayes_test_predictions.csv"),
                 row.names = FALSE)
writeLines(capture.output({
  cat("Mixed-feature Naive Bayes\n")
  cat("Target: sideEffects_3class\n")
  cat("Predictors: rating (Gaussian), condition and effectiveness (categorical)\n")
  cat("Categorical smoothing: Laplace alpha =", laplace_alpha, "\n")
  cat("Training rows:", nrow(train), " Testing rows:", nrow(test), "\n\n")
  cat("Class priors:\n")
  print(class_priors)
  cat("\nTest confusion matrix (rows = actual, columns = predicted):\n")
  print(confusion)
  cat("\nOverall test metrics:\n")
  print(overall_metrics, row.names = FALSE)
  cat("\nPer-class test metrics:\n")
  print(class_metrics, row.names = FALSE)
}), file.path(output_dir, "naive_bayes_summary.txt"))

cat("Naive Bayes training and test evaluation complete.\n")
cat("Training rows:", nrow(train), " Test rows:", nrow(test), "\n")
cat("Test confusion matrix (rows = actual, columns = predicted):\n")
print(confusion)
cat("Overall test metrics:\n")
print(overall_metrics, row.names = FALSE)
cat("Per-class test metrics:\n")
print(class_metrics, row.names = FALSE)
