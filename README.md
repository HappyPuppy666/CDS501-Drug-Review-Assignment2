# Member B Submission — Drug Review Models

## Project and research question

This package contains Member B's completed data preparation, Decision Tree, Naive Bayes, and evaluation work for CDS501 Assignment 2. The modelling question is:

> Can patient-reported severe side effects be predicted using medication ratings, perceived treatment effectiveness, and medical conditions?

The source dataset is `data/Druglib_Reviews.xlsx`. Its existing `original_split` assignments are preserved: 3,107 training rows (about 75%) and 1,036 testing rows (about 25%). The scripts do not create another train/test split.

## Target and predictors

The target is `sideEffects_3class`, derived from the source `sideEffects` labels:

- Class 1: No Side Effects
- Class 2: Mild + Moderate Side Effects
- Class 3: Severe + Extremely Severe Side Effects

The only predictors are `rating`, `condition`, and `effectiveness`. `urlDrugName` and `record_id` are not model predictors. The visualisation sidecar retains record IDs separately so saved test predictions can be aligned to source rows.

## Model methods and results

Both models use the same prepared 75/25 train/test rows and the same three-class target.

- **Decision Tree:** `rpart` classification tree using Gini splitting. Condition is grouped using the nine most common non-`__OTHER__` training conditions plus `__OTHER__`; the mapping is based on training rows. Pruning uses the one-standard-error rule on 10-fold training cross-validation. The selected CP is `0.00440976933514247`, with 2 splits.
- **Naive Bayes:** mixed-feature base R implementation. `rating` uses a Gaussian likelihood; `condition` and `effectiveness` use categorical likelihoods with Laplace alpha 1. Parameters are saved from training data.

Evaluation on the shared 1,036-row test set:

| Model | Accuracy | Macro Precision | Macro Recall | Macro F1 | Macro Specificity |
|---|---:|---:|---:|---:|---:|
| Decision Tree | 68.92% | 67.80% | 65.93% | 66.68% | 81.33% |
| Naive Bayes | 65.15% | 63.06% | 64.25% | 63.50% | 80.05% |

## Files

- `data/Druglib_Reviews.xlsx` — copied source workbook.
- `R/01_modeling_prep.R` — validates the workbook and prepares target, predictors, and fixed split outputs.
- `R/02_train_models.R` — Decision Tree fit, pruning, and test evaluation.
- `R/02_train_naive_bayes.R` — Naive Bayes fit and test evaluation.
- `R/03_evaluation.R` — shared metric recalculation and model comparison from saved predictions.
- `R/README.md` — script order and package requirements.
- `outputs/modeling_train.*`, `outputs/modeling_test.*`, and `outputs/visualization_attributes.*` — prepared split and non-predictor ID sidecar.
- `outputs/decision_tree_predictions.csv` and `outputs/naive_bayes_predictions.csv` — 1,036 test predictions, actual labels, and three class probabilities with aligned record IDs.
- `outputs/decision_tree_model_summary.txt`, `decision_tree_cp_table.csv`, and `decision_tree_pruning_summary.csv` — selected tree, pruning decision, and aggregate 10-fold CV CP results. Fold-by-fold results were not saved.
- `outputs/decision_tree_pruned.rds` and `decision_tree_unpruned.rds` — saved tree objects.
- `outputs/naive_bayes_parameters_summary.txt`, `naive_bayes_class_priors.csv`, `naive_bayes_rating_gaussian_parameters.csv`, `naive_bayes_condition_likelihoods.csv`, and `naive_bayes_effectiveness_likelihoods.csv` — fitted Naive Bayes parameters extracted from the saved model object.
- `outputs/naive_bayes_model.rds` — saved Naive Bayes parameter object.
- `outputs/model_comparison_*.csv` and `model_comparison_summary.txt` — shared overall and per-class evaluation outputs and confusion matrices.
- Other `decision_tree_*` and `naive_bayes_*` output files — saved per-model predictions, metrics, confusion matrices, and summaries.
- `outputs/member_b_r_scripts.txt` — exact four R script paths used.

To run the scripts in RStudio from this folder, use the order and commands in `R/README.md`. Data preparation requires `readxl`; the Decision Tree requires `rpart`. The Naive Bayes and evaluation scripts use base R.
