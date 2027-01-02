# ============================================================
# CDS501 ASSIGNMENT 2
# MEMBER A - MODEL 1: MULTINOMIAL LOGISTIC REGRESSION
# STEP 1: DATA PREPARATION AND STRATIFIED SAMPLING
# ============================================================

# 1. Install and load required packages

packages <- c("readxl", "dplyr", "caret")

for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p)
  }
}

library(readxl)
library(dplyr)
library(caret)

# 2. Load dataset

drug_data <- read_excel(file.choose())

# Check dataset
dim(drug_data)
str(drug_data)
head(drug_data)

# 3. Create three-class target variable

drug_data <- drug_data %>%
  mutate(
    sideEffects_3class = case_when(
      sideEffects == "No Side Effects" ~ "Class 1",
      sideEffects %in% c(
        "Mild Side Effects",
        "Moderate Side Effects"
      ) ~ "Class 2",
      sideEffects %in% c(
        "Severe Side Effects",
        "Extremely Severe Side Effects"
      ) ~ "Class 3",
      TRUE ~ NA_character_
    )
  )

# Set Class 1 as reference category
drug_data$sideEffects_3class <- factor(
  drug_data$sideEffects_3class,
  levels = c("Class 1", "Class 2", "Class 3")
)

# 4. Select required variables

model_data <- drug_data %>%
  select(
    rating,
    condition,
    effectiveness,
    sideEffects_3class
  )

# 5. Handle missing condition

model_data$condition <- tolower(
  trimws(as.character(model_data$condition))
)

model_data$condition[
  is.na(model_data$condition) |
    model_data$condition == ""
] <- "unknown"

# 6. Check target class distribution

cat("\nTARGET CLASS DISTRIBUTION\n")

print(table(model_data$sideEffects_3class))

print(
  round(
    prop.table(table(model_data$sideEffects_3class)) * 100,
    2
  )
)

# 7. Perform stratified 75/25 train-test split

set.seed(501)

train_index <- createDataPartition(
  model_data$sideEffects_3class,
  p = 0.75,
  list = FALSE
)

train_data <- model_data[train_index, ]
test_data  <- model_data[-train_index, ]

# 8. Handle high-cardinality condition variable
# Minimum frequency threshold = 10 in training data

condition_frequency <- table(train_data$condition)

frequent_conditions <- names(
  condition_frequency[condition_frequency >= 10]
)

train_data$condition <- ifelse(
  train_data$condition %in% frequent_conditions,
  train_data$condition,
  "Other"
)

test_data$condition <- ifelse(
  test_data$condition %in% frequent_conditions,
  test_data$condition,
  "Other"
)

# 9. Convert categorical variables into factors

condition_levels <- sort(unique(train_data$condition))
effectiveness_levels <- sort(unique(train_data$effectiveness))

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

# 10. Check training and testing distributions

cat("\nTRAINING DATA:", nrow(train_data), "\n")
print(table(train_data$sideEffects_3class))

cat("\nTESTING DATA:", nrow(test_data), "\n")
print(table(test_data$sideEffects_3class))

# 11. Save prepared datasets

dir.create("outputs/Model_1_Logistic_Regression",
           recursive = TRUE,
           showWarnings = FALSE)

write.csv(
  train_data,
  "outputs/Model_1_Logistic_Regression/train_data.csv",
  row.names = FALSE
)

write.csv(
  test_data,
  "outputs/Model_1_Logistic_Regression/test_data.csv",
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
  "outputs/Model_1_Logistic_Regression/prepared_data.rds"
)

cat("\nSTEP 1 COMPLETED SUCCESSFULLY\n")