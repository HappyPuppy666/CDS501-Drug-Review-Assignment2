# Member C: shared stratified split; do not use the original_split column.
# Run from the extracted project directory, e.g. source("R/01_modeling_prep.R")
library(readxl)
SEED <- 501
set.seed(SEED)
classes <- c("No", "Mild_Moderate", "Severe_Extreme")
path <- Sys.getenv("DRUG_DATA", unset = "Druglib_Reviews.xlsx")
raw <- as.data.frame(read_excel(path, sheet = "Drug_Reviews"))
stopifnot(!anyDuplicated(raw$record_id))
label_map <- c("No Side Effects"="No", "Mild Side Effects"="Mild_Moderate",
               "Moderate Side Effects"="Mild_Moderate",
               "Severe Side Effects"="Severe_Extreme",
               "Extremely Severe Side Effects"="Severe_Extreme")
d <- raw[, c("record_id","rating","effectiveness","condition","sideEffects")]
d$target <- factor(unname(label_map[as.character(d$sideEffects)]), levels=classes)
d$condition <- tolower(trimws(d$condition))
d$condition[is.na(d$condition) | d$condition==""] <- "__missing__"
d$effectiveness <- trimws(d$effectiveness)
stopifnot(!anyNA(d[,c("rating","effectiveness","condition","target")]))
dir.create("results_r", showWarnings=FALSE)
dir.create("models_r", showWarnings=FALSE)
# Reuse the supplied manifest so all members and languages share EXACT test IDs.
# If the manifest is absent, generate a new 75/25 stratified split with R's seed.
if (file.exists("split_manifest.csv")) {
  manifest <- read.csv("split_manifest.csv", stringsAsFactors=FALSE)
  stopifnot(!anyDuplicated(manifest$record_id),
            setequal(d$record_id, manifest$record_id))
  manifest <- manifest[match(d$record_id, manifest$record_id), ]
} else {
  manifest <- data.frame(record_id=d$record_id, partition="test", cv_fold=0L)
  for (cl in classes) {
    ix <- which(d$target==cl)
    train_ix <- sample(ix, size=round(.75*length(ix)))
    manifest$partition[train_ix] <- "train"
    manifest$cv_fold[train_ix] <- sample(rep(1:5, length.out=length(train_ix)))
  }
  write.csv(manifest,"split_manifest.csv",row.names=FALSE)
}
stopifnot(all(manifest$partition %in% c("train","test")),
          all(manifest$cv_fold[manifest$partition=="test"]==0),
          all(manifest$cv_fold[manifest$partition=="train"] %in% 1:5))
train <- d[manifest$partition=="train",]
test <- d[manifest$partition=="test",]
fold <- manifest$cv_fold[manifest$partition=="train"]
stopifnot(!any(train$record_id %in% test$record_id), nrow(train)+nrow(test)==nrow(d))
split <- table(d$target,manifest$partition)
print(split)
write.csv(as.data.frame.matrix(split),"results_r/split_summary.csv")
# Learn rare-condition grouping on the training portion of each fold ONLY.
fit_schema <- function(df) {
  counts <- table(df$condition)
  list(common=sort(names(counts[counts>=10])),
       eff=sort(unique(df$effectiveness)))
}
prep <- function(df,schema) {
  condition <- ifelse(df$condition %in% schema$common, df$condition, "__other__")
  eff <- ifelse(df$effectiveness %in% schema$eff, df$effectiveness, "__other__")
  data.frame(rating=as.numeric(df$rating),
    effectiveness=factor(eff, levels=unique(c(schema$eff,"__other__"))),
    condition=factor(condition, levels=unique(c(schema$common,"__other__"))))
}
encode <- function(df,schema) {
  z <- prep(df,schema)
  # Explicit one-hot columns; always keep other levels and stable column names.
  x <- model.matrix(~rating+effectiveness+condition-1, data=z,
    contrasts.arg=list(effectiveness=contrasts(z$effectiveness,contrasts=FALSE),
                       condition=contrasts(z$condition,contrasts=FALSE)))
  x <- as.data.frame(x)
  names(x) <- make.names(names(x),unique=TRUE)
  x
}
# One-vs-rest per-class metrics; zero predicted positives -> precision=0.
metrics <- function(actual,pred) {
  cm <- table(factor(actual,levels=classes),factor(pred,levels=classes))
  tp <- diag(cm); fp <- colSums(cm)-tp; fn <- rowSums(cm)-tp
  tn <- sum(cm)-tp-fp-fn
  safe <- function(a,b) ifelse(b==0,0,a/b)
  precision <- safe(tp,tp+fp); recall <- safe(tp,tp+fn)
  f1 <- safe(2*precision*recall,precision+recall)
  data.frame(class=classes,precision=precision,recall=recall,
    specificity=safe(tn,tn+fp),f1=f1,support=rowSums(cm),row.names=NULL)
}
