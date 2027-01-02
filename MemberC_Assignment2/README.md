# Member C — CDS501 Assignment 2

## Status
Executed in RStudio on Windows (R 4.6.2, ranger 0.18.0, readxl 1.6.0); the uploaded actual output metrics have been independently checked against test probabilities and labels. The 12 parameter configurations, 60 fold scores, selected hyperparameters and aggregate confusion matrices all agree. Decision Tree and Naive Bayes are Member B's models; no duplicate training. Logistic Regression is awaiting Member A.

## What to run
Place this MemberC_Assignment2 folder inside the existing repository alongside R, data and outputs. Merge with your local MemberC_Assignment2 folder; DO NOT delete your existing results/random_forest.rds or results/rf_test_predictions.csv. These two files are not included in the public-upload package to avoid publishing individual records or unapproved model artifacts. Retain and share them privately with authorised teammates if needed. If running from a fresh repository, use:
```r
install.packages(c("readxl", "ranger"))
source("MemberC_Assignment2/run_member_c.R")
```
The team used the workbook's fixed original_split (3,107 training and 1,036 testing). It is not a newly stratified holdout. CV is stratified on training only with seed 501. Confirm this partition with the group/lecturer; any replacement split requires all models to retrain together.
The workbook has a literal n/a condition string (not a missing R readxl cell). It maps to __OTHER__ under the training-frequency rule. The R audit reports zero actual NA condition cells and PASS on raw-to-CSV alignment, and unique IDs. The earlier apparent missing value was due to another reader automatically interpreting "n/a" as NA; no B code correction is required for this specific workbook.

## Actual results
Best RF: 300 trees, mtry 1, min.node.size 5. Mean CV accuracy 0.665916, macro F1 0.644012, fold SD 0.028375.
Holdout: accuracy 0.692085, macro precision 0.688880, macro recall 0.651495, macro F1 0.666706, macro specificity 0.811114, macro OvR AUC 0.836063; severe recall 0.638614, severe precision 0.737143, severe OvR AUC 0.917839.
Confusion matrices and scores verified against all available predictions. The Random Forest is strongest among the three on accuracy and macro AUC, not severe recall. The final model decision requires Logistic Regression.

## Member A input
Confirm exact train/test IDs and test row order; ask for outputs/logistic_regression_test_predictions.csv containing:
test_row, actual, predicted, Class 1: No Side Effects, Class 2: Mild + Moderate Side Effects, Class 3: Severe + Extremely Severe Side Effects. Include record_id where possible. Keep predictions private if publication is not authorized. After putting A's prediction file in the local outputs folder, run:
```r
source("MemberC_Assignment2/run_evaluation_only.R")
```
This updates the aggregates without refitting models; RF predictions must remain in results locally.
Do not claim a full four-model cold run until all inputs are available and team performs the full run.

## Upload steps
In your own branch member-c-assignment2, add only this folder (not the repository ZIP, source workbook or other members' files). Review the tree and open a pull request to main. Do not upload the CSV of individual RF predictions or RDS publicly without group authorization. Both are ignored by .gitignore but browser uploads do not enforce gitignore, so use this sanitized package.
The plot styling and tied-score ROC line interpolation were improved in the evaluation R script after reviewing uploaded figures. These plotting-only changes have not been runtime-tested in R here. The replacement PNGs in results were regenerated from the validated output CSVs and probabilities using the available analysis tools; CV and feature importance graphs are original R outputs. Numeric results are unchanged.
