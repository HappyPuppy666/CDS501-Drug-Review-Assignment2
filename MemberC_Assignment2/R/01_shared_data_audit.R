# Member C: audit the existing split without altering Member B's files.
# Run from the repository root using source("MemberC_Assignment2/run_member_c.R").
classes <- c("Class 1: No Side Effects", "Class 2: Mild + Moderate Side Effects",
             "Class 3: Severe + Extremely Severe Side Effects")
short_classes <- c("No", "Mild / Moderate", "Severe / Extreme")
features <- c("rating", "condition", "effectiveness")
repo <- if (file.exists("outputs/modeling_train.csv")) "." else ".."
if (!file.exists(file.path(repo, "outputs", "modeling_train.csv")))
  stop("Start in the extracted GitHub repository root.")
member_dir <- file.path(repo, "MemberC_Assignment2")
out <- file.path(member_dir, "results")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
read_output <- function(name) read.csv(file.path(repo, "outputs", name),
                                        check.names = FALSE, stringsAsFactors = FALSE)
write_result <- function(x, name) write.csv(x, file.path(out, name), row.names = FALSE)
train <- read_output("modeling_train.csv")
test <- read_output("modeling_test.csv")
sidecar <- read_output("visualization_attributes.csv")
stopifnot(nrow(train) == 3107L, nrow(test) == 1036L,
          identical(names(train), c("sideEffects_3class", features)),
          identical(names(test), names(train)), !anyNA(train), !anyNA(test),
          !anyDuplicated(sidecar$record_id), nrow(sidecar) == 4143L)
if (!requireNamespace("readxl", quietly = TRUE))
  stop("Install readxl before running the raw-data audit.")
raw <- as.data.frame(readxl::read_excel(file.path(repo, "data", "Druglib_Reviews.xlsx"),
                                        sheet = "Drug_Reviews"))
target_map <- setNames(classes[c(1,2,2,3,3)], c("No Side Effects",
  "Mild Side Effects", "Moderate Side Effects", "Severe Side Effects",
  "Extremely Severe Side Effects"))
raw$sideEffects_3class <- unname(target_map[as.character(raw$sideEffects)])
stopifnot(!anyNA(raw$sideEffects_3class), !anyDuplicated(raw$record_id),
          identical(as.character(raw$record_id), as.character(sidecar$record_id)),
          identical(as.character(raw$original_split), as.character(sidecar$original_split)),
          identical(raw$sideEffects_3class, sidecar$sideEffects_3class))
raw_train <- raw[raw$original_split == "Train", , drop = FALSE]
raw_test <- raw[raw$original_split == "Test", , drop = FALSE]
stopifnot(nrow(raw_train) == nrow(train), nrow(raw_test) == nrow(test))
# Fit the condition vocabulary on training data only. Missing, rare and unseen
# conditions map to __OTHER__. This reproduces the actual uploaded model frames.
prepare_pair <- function(a, b) {
  counts <- table(as.character(a$condition))
  known <- sort(names(counts)[counts >= 5L])
  eff <- sort(unique(as.character(a$effectiveness)))
  prep <- function(d) {
    cond <- as.character(d$condition)
    cond[is.na(cond) | !cond %in% known] <- "__OTHER__"
    data.frame(sideEffects_3class = factor(d$sideEffects_3class, levels = classes),
               rating = as.numeric(d$rating),
               condition = factor(cond, levels = c(known, "__OTHER__")),
               effectiveness = factor(d$effectiveness, levels = eff))
  }
  list(train = prep(a), test = prep(b), known = known, effectiveness = eff)
}
full <- prepare_pair(raw_train, raw_test)
for (pair in list(list(train, full$train), list(test, full$test))) {
  for (col in names(pair[[1]]))
    stopifnot(identical(as.character(pair[[1]][[col]]),
                        as.character(pair[[2]][[col]])))
}
train <- full$train
test <- full$test
test_ids <- as.character(raw_test$record_id)
split_counts <- data.frame(class = classes,
  train = as.integer(table(train$sideEffects_3class)),
  test = as.integer(table(test$sideEffects_3class)))
split_counts$total <- split_counts$train + split_counts$test
write_result(split_counts, "split_summary.csv")
write_result(data.frame(check = c("Train rows", "Test rows", "Missing raw condition",
                                 "Raw-to-CSV row match", "Test record IDs unique"),
                        value = c(nrow(train), nrow(test), sum(is.na(raw$condition)),
                                  "PASS", "PASS")), "data_audit.csv")
cat("Shared split verified:", nrow(train), "train;", nrow(test), "test.\n")
print(split_counts)
# Record-level mapping is available in memory, not published by this script.
