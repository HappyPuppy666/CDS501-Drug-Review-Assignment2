# CDS501 Assignment 2 — Member C only (R)

## Scope
This revised package contains ONLY Member C's responsibilities:
- Reproducible stratified 75%/25% split (seed 501), shared across the group.
- Random Forest model training and 5-fold cross-validation tuning.
- Evaluation of Random Forest, and evaluation of the other models ONLY when the teammates provide their actual predictions.
- Reproducibility and Git upload instructions.

Logistic Regression, Decision Tree and Naive Bayes are implemented and tuned by the assigned teammates. This package does not train, tune, or include accuracy results for their models. All prior Python scripts and benchmark outputs are removed. No R-derived model accuracy or .rds file is supplied because R is unavailable in the execution workspace. Actual R outcomes will be created locally after running the scripts.

## File structure
- R/01_modeling_prep.R: shared data preparation, split and fold-specific feature encoding.
- R/02_train_models.R: ONLY Random Forest training, tuning, prediction and model saving.
- R/03_evaluation.R: metrics and confusion matrices from actual available predictions. Other models remain pending until supplied.
- run_assignment2.R: entry point.
- split_manifest.csv: original verified partition and CV fold IDs; identical to prior package.
- verified_split/split_summary.csv: actual class-wise split counts from supplied data.
- templates/teammate_predictions.csv: empty header template for Members A/B.
- MEMBER_C_RESULTS.md: actual split facts and pending R results.
- GIT_UPLOAD_STEPS.md: Git instructions.

## Run in RStudio
1. Extract the ZIP. Copy your supplied Druglib_Reviews.xlsx to the extracted project folder (do not commit it to a public repository).
2. Install libraries once:
   ```r
   install.packages(c("readxl", "ranger"))
   ```
3. Set the working directory to MemberC_Assignment2 using Session > Set Working Directory > Choose Directory.
4. Run:
   ```r
   source("run_assignment2.R")
   ```

The scripts will produce results_r/ and models_r/random_forest.rds. The evaluation initially includes Random Forest only. The RF grid tests 150/300 trees, sqrt/half the encoded features, and min.node.size 2/5 using 5-fold macro F1. Keep the final RF CV selection based only on training folds. The test data is not used for tuning. If the workbook is elsewhere, set Sys.setenv(DRUG_DATA="C:/path/Druglib_Reviews.xlsx") first.

## Evaluate the teammate models (do not train them)
Ask Members A and B to predict the same 1,036 test records using split_manifest.csv. They should fill the provided header template with one row per test record per model; combine the files and save as results_r/teammate_predictions.csv. Expected names: Logistic Regression, Decision Tree, Naive Bayes. Actual/predicted labels: No, Mild_Moderate, Severe_Extreme. Probabilities must be numeric, non-negative and sum to 1. Each model must use all and only the original test record IDs.

Then run:
```r
source("R/03_evaluation.R")
```
The evaluation computes accuracy, macro precision/recall/F1, specificity, severe-class metrics and macro one-vs-rest AUC from received predictions; it does not fit models. model_status.csv marks models pending or evaluated. Do not report comparison results before receiving teammate predictions and verifying their test IDs.

## Quality control
Confirm 3,107 training and 1,036 test records, with 186 severe/extreme test records. Every confusion matrix must sum to 1,036. Run the R pipeline twice in fresh sessions and compare the generated metrics/checksums; retain sessionInfo.txt. R execution and model-level cold run are pending in the user's RStudio environment. The shared split has been verified against the uploaded dataset. The target is derived from self-reported reviews; this is an academic classification task, not a clinical decision tool.

Share the split manifest privately with authorized teammates; do not commit raw reviews or unapproved record-level predictions publicly.
