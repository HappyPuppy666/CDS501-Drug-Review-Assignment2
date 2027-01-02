# ============================================================
# CDS501 ASSIGNMENT 2
# MEMBER A - MODEL 1: MULTINOMIAL LOGISTIC REGRESSION
# STEP 1: DATA PREPARATION USING GROUP-AGREED ORIGINAL SPLIT
# ============================================================

# 1. Install and load required packages

packages <- c("readxl", "dplyr")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

library(readxl)
library(dplyr)

# 2. Load original dataset

drug_data <- read_excel(
  "data/Druglib_Reviews.xlsx",
  sheet = "Drug_Reviews"
)

# Check dataset
cat("Dataset dimensions:\n")
print(dim(drug_data))

# 3. Validate original train-test split

if (anyNA(drug_data$original_split) ||
    !setequal(
      unique(as.character(drug_data$original_split)),
      c("Train", "Test")
    )) {
  stop("Invalid original_split values.")
}

cat("\nORIGINAL SPLIT DISTRIBUTION\n")
print(table(drug_data$original_split))

# 4. Create three-class target variable

target_map <- c(
  "No Side Effects" = "Class 1: No Side Effects",
  "Mild Side Effects" = "Class 2: Mild + Moderate Side Effects",
  "Moderate Side Effects" = "Class 2: Mild + Moderate Side Effects",
  "Severe Side Effects" = "Class 3: Severe + Extremely Severe Side Effects",
  "Extremely Severe Side Effects" = "Class 3: Severe + Extremely Severe Side Effects"
)

unknown_labels <- setdiff(
  unique(as.character(drug_data$sideEffects)),
  names(target_map)
)

if (length(unknown_labels) > 0) {
  stop(
    "Unmapped sideEffects labels: ",
    paste(unknown_labels, collapse = ", ")
  )
}

class_levels <- c(
  "Class 1: No Side Effects",
  "Class 2: Mild + Moderate Side Effects",
  "Class 3: Severe + Extremely Severe Side Effects"
)

drug_data$sideEffects_3class <- factor(
  unname(target_map[as.character(drug_data$sideEffects)]),
  levels = class_levels
)

# 5. Select modelling variables

model_data <- drug_data %>%
  select(
    record_id,
    rating,
    condition,
    effectiveness,
    sideEffects_3class,
    original_split
  )

# Check required fields for missing values
if (anyNA(model_data[
  c("rating", "condition", "effectiveness", "sideEffects_3class")
])) {
  stop("Missing values found in required modelling variables.")
}

if (!is.numeric(model_data$rating)) {
  stop("Rating must be numeric.")
}

# 6. Separate training and testing data
# Preserve the original group-agreed split

train_data <- model_data %>%
  filter(original_split == "Train")

test_data <- model_data %>%
  filter(original_split == "Test")

cat("\nTRAINING RECORDS:", nrow(train_data), "\n")
cat("TESTING RECORDS:", nrow(test_data), "\n")

# 7. Handle high-cardinality condition variable
# Minimum frequency threshold = 5 in training data

condition_min_count <- 5L

condition_frequency <- table(
  as.character(train_data$condition)
)

frequent_conditions <- names(
  condition_frequency[
    condition_frequency >= condition_min_count
  ]
)

other_label <- "__OTHER__"

if (other_label %in% unique(as.character(model_data$condition))) {
  stop("Reserved condition label already exists in source data.")
}

train_data$condition <- ifelse(
  as.character(train_data$condition) %in% frequent_conditions,
  as.character(train_data$condition),
  other_label
)

test_data$condition <- ifelse(
  as.character(test_data$condition) %in% frequent_conditions,
  as.character(test_data$condition),
  other_label
)

# 8. Convert categorical variables into factors
# Factor levels are learned from training data only

condition_levels <- c(
  sort(frequent_conditions),
  other_label
)

effectiveness_levels <- sort(
  unique(as.character(train_data$effectiveness))
)

unseen_effectiveness <- setdiff(
  unique(as.character(test_data$effectiveness)),
  effectiveness_levels
)

if (length(unseen_effectiveness) > 0) {
  stop(
    "Unseen effectiveness levels in testing data: ",
    paste(unseen_effectiveness, collapse = ", ")
  )
}

train_data$condition <- factor(
  train_data$condition,
  levels = condition_levels
)

test_data$condition <- factor(
  test_data$condition,
  levels = condition_levels
)

train_data$effectiveness <- factor(
  train_data$effectiveness,
  levels = effectiveness_levels
)

test_data$effectiveness <- factor(
  test_data$effectiveness,
  levels = effectiveness_levels
)

# 9. Remove identifier and split column from model inputs

train_data <- train_data %>%
  select(
    rating,
    condition,
    effectiveness,
    sideEffects_3class
  )

test_data <- test_data %>%
  select(
    rating,
    condition,
    effectiveness,
    sideEffects_3class
  )

# 10. Check training and testing distributions

cat("\nTRAINING CLASS DISTRIBUTION\n")
print(table(train_data$sideEffects_3class))

cat("\nTESTING CLASS DISTRIBUTION\n")
print(table(test_data$sideEffects_3class))

# 11. Save prepared datasets

output_dir <- "outputs/Model_1_Logistic_Regression"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  train_data,
  file.path(output_dir, "train_data.csv"),
  row.names = FALSE
)

write.csv(
  test_data,
  file.path(output_dir, "test_data.csv"),
  row.names = FALSE
)

saveRDS(
  list(
    train = train_data,
    test = test_data,
    condition_levels = condition_levels,
    effectiveness_levels = effectiveness_levels,
    frequent_conditions = frequent_conditions
  ),
  file.path(output_dir, "prepared_data.rds")
)

cat("\nSTEP 1 COMPLETED SUCCESSFULLY\n")