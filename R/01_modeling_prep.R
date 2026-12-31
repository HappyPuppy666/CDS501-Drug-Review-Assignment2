# 01_modeling_prep.R
# Prepare the fixed, group-agreed Drug Review train/test data for classification.
# The source workbook is read only. This script preserves every original_split
# assignment and does not fit models or create a new split.

required_packages <- c("readxl")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
                                               quietly = TRUE, FUN.VALUE = logical(1))]
if (length(missing_packages) > 0L) {
  stop("Install the required package(s) before running: ",
       paste(missing_packages, collapse = ", "))
}

# Find the script location in both Rscript and RStudio's Source workflow.
# All data/output locations below are then built relative to the project root.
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
  # If the file is run line-by-line in RStudio, use the current directory or
  # its parent when either one contains this project's expected data workbook.
  candidates <- normalizePath(c(getwd(), file.path(getwd(), "..")),
                              winslash = "/", mustWork = TRUE)
  has_dataset <- file.exists(file.path(candidates, "data", "Druglib_Reviews.xlsx"))
  if (!any(has_dataset)) {
    stop("Could not locate the project root. Open the project in RStudio or source ",
         "R/01_modeling_prep.R from the project folder.")
  }
  project_dir <- candidates[which(has_dataset)[[1]]]
}
input_file <- file.path(project_dir, "data", "Druglib_Reviews.xlsx")
output_dir <- file.path(project_dir, "outputs")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(input_file)) stop("Dataset not found: ", input_file)
raw <- as.data.frame(readxl::read_excel(input_file, sheet = "Drug_Reviews"),
                     stringsAsFactors = FALSE)

required_columns <- c("record_id", "urlDrugName", "rating", "effectiveness",
                      "sideEffects", "condition", "original_split")
missing_columns <- setdiff(required_columns, names(raw))
if (length(missing_columns)) {
  stop("Dataset is missing required column(s): ", paste(missing_columns, collapse = ", "))
}

# Validate, then keep the existing group split unchanged.
if (anyNA(raw$original_split) || !setequal(unique(as.character(raw$original_split)),
                                            c("Train", "Test"))) {
  stop("original_split must contain only non-missing Train and Test values.")
}
split_counts <- table(factor(raw$original_split, levels = c("Train", "Test")))
if (sum(split_counts) != nrow(raw)) stop("Split counts do not cover all source rows.")

# Map the five source labels to the planner's three classes.
target_map <- c(
  "No Side Effects" = "Class 1: No Side Effects",
  "Mild Side Effects" = "Class 2: Mild + Moderate Side Effects",
  "Moderate Side Effects" = "Class 2: Mild + Moderate Side Effects",
  "Severe Side Effects" = "Class 3: Severe + Extremely Severe Side Effects",
  "Extremely Severe Side Effects" = "Class 3: Severe + Extremely Severe Side Effects"
)
unknown_labels <- setdiff(unique(as.character(raw$sideEffects)), names(target_map))
if (length(unknown_labels)) {
  stop("Unmapped sideEffects label(s): ", paste(unknown_labels, collapse = "; "))
}
class_levels <- unname(target_map[c("No Side Effects", "Mild Side Effects",
                                    "Severe Side Effects")])
raw$sideEffects_3class <- unname(target_map[as.character(raw$sideEffects)])
raw$sideEffects_3class <- factor(raw$sideEffects_3class, levels = class_levels)

# The model uses only the three specified predictors. rating stays numeric;
# condition and effectiveness are categorical factors. urlDrugName is kept in
# a separate sidecar for later visualisation and cannot enter either model frame.
if (anyNA(raw[c("rating", "condition", "effectiveness", "sideEffects_3class")])) {
  stop("Missing values found in a required modelling field; inspect source data first.")
}
if (!is.numeric(raw$rating)) stop("rating must be numeric in the source workbook.")

train_rows <- raw$original_split == "Train"
test_rows <- raw$original_split == "Test"

# High-cardinality condition values can be absent from training and therefore
# cannot be represented by a train-learned factor at prediction time. Learn a
# minimum-frequency rule from training rows only; fold rare training values and
# any test value outside the training vocabulary into a shared Other category.
# This uses predictor values only and does not inspect test outcomes.
condition_min_count <- 5L
condition_train_counts <- table(as.character(raw$condition[train_rows]))
known_conditions <- names(condition_train_counts)[condition_train_counts >= condition_min_count]
other_label <- "__OTHER__"
if (other_label %in% unique(as.character(raw$condition))) {
  stop("Reserved condition label __OTHER__ already occurs in source data.")
}
condition_clean <- as.character(raw$condition)
condition_clean[!condition_clean %in% known_conditions] <- other_label
condition_levels <- c(sort(known_conditions), other_label)

effectiveness_levels <- sort(unique(as.character(raw$effectiveness[train_rows])))
unseen_effectiveness <- setdiff(unique(as.character(raw$effectiveness[test_rows])),
                                effectiveness_levels)
if (length(unseen_effectiveness)) {
  stop("Test contains effectiveness level(s) absent from training: ",
       paste(unseen_effectiveness, collapse = "; "))
}

# Build separate model frames that contain no identifier, split marker, or drug
# name. Factor levels are fixed from the training data, preventing test-driven
# encoding decisions and ensuring both models receive the same feature schema.
model_frame <- data.frame(
  sideEffects_3class = raw$sideEffects_3class,
  rating = raw$rating,
  condition = factor(condition_clean, levels = condition_levels),
  effectiveness = factor(as.character(raw$effectiveness), levels = effectiveness_levels),
  check.names = FALSE
)
train <- model_frame[train_rows, , drop = FALSE]
test <- model_frame[test_rows, , drop = FALSE]

# Retain row keys and the drug name separately for later grouped visualisation.
# This sidecar is not an input to Decision Tree or Naive Bayes.
visualization_attributes <- data.frame(
  record_id = raw$record_id,
  urlDrugName = as.character(raw$urlDrugName),
  sideEffects_3class = raw$sideEffects_3class,
  original_split = as.character(raw$original_split),
  check.names = FALSE
)

# Checks guard the target mapping, unchanged split, and leakage boundary.
stopifnot(nrow(train) == unname(split_counts[["Train"]]),
          nrow(test) == unname(split_counts[["Test"]]),
          identical(names(train), c("sideEffects_3class", "rating", "condition", "effectiveness")),
          identical(names(test), names(train)),
          !anyNA(train), !anyNA(test),
          identical(levels(train$sideEffects_3class), class_levels),
          identical(levels(test$sideEffects_3class), class_levels),
          !("urlDrugName" %in% names(train)), !("record_id" %in% names(train)))

# Save reusable R objects and inspectable CSV copies. The source workbook is
# never written to. CSVs preserve category labels; RDS files preserve factors.
saveRDS(train, file.path(output_dir, "modeling_train.rds"))
saveRDS(test, file.path(output_dir, "modeling_test.rds"))
saveRDS(visualization_attributes,
        file.path(output_dir, "visualization_attributes.rds"))
utils::write.csv(train, file.path(output_dir, "modeling_train.csv"), row.names = FALSE,
                 na = "")
utils::write.csv(test, file.path(output_dir, "modeling_test.csv"), row.names = FALSE,
                 na = "")
utils::write.csv(visualization_attributes,
                 file.path(output_dir, "visualization_attributes.csv"), row.names = FALSE,
                 na = "")

cat("Preparation complete.\n")
cat("Existing split rows — Train:", nrow(train), "Test:", nrow(test), "\n")
cat("Three-class target counts (all rows):\n")
print(table(raw$sideEffects_3class))
cat("Condition levels retained from training:", length(known_conditions),
    "Rare or unseen values mapped to __OTHER__:\n")
print(table(factor(condition_clean, levels = condition_levels))[[other_label]])
cat("Model predictors: rating, condition, effectiveness. Drug name is sidecar only.\n")
