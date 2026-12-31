# R scripts

These scripts use paths relative to the project folder. Open the project folder
in RStudio, then run the commands below in the Console from the project root.

```r
source("R/01_modeling_prep.R")
source("R/02_train_models.R")
source("R/02_train_naive_bayes.R")
source("R/03_evaluation.R")
```

Run them in order. The first script prepares data; the next two train the
separate Member B models; the last script evaluates their saved predictions.
The modelling scripts use the prepared RDS files and keep the existing
`original_split` assignments. The evaluation script does not retrain models or
create a split.

## Script roles

1. `01_modeling_prep.R` — reads and validates the source workbook, derives
   `sideEffects_3class`, and writes the prepared training, testing, and
   visualisation CSV/RDS files. It preserves the supplied 75/25
   `original_split` assignments.
2. `02_train_models.R` — fits, prunes, and evaluates the Decision Tree using
   `rpart`.
3. `02_train_naive_bayes.R` — fits and evaluates the mixed-feature Naive Bayes
   model using base R and the same prepared training/testing RDS files.
4. `03_evaluation.R` — verifies that both saved prediction files match the
   prepared test rows, then writes shared overall, per-class, and confusion
   matrix comparison outputs.

## Requirements and outputs

- R with the `readxl` package for data preparation.
- The `rpart` package for the Decision Tree. Naive Bayes and evaluation use
  base R.

Prepared data and model artifacts are saved in `outputs/`. Decision Tree files
use the `decision_tree_` prefix, Naive Bayes files use `naive_bayes_`, and the
combined evaluation files use `model_comparison_`.
