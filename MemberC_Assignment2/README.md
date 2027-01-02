# CDS501 Assignment 2 – Member C final evaluation

Source: repository main commit 18ef825f9d938353d87c1fe92741c8dc98bc7d9c (merged 2 January 2027).
The four models now use the group-agreed workbook original_split (3,107 train, 1,036 test).
A's exported train/test frames match the shared frames row-for-row; prediction labels match the test order. RF record IDs were checked. A/B predictions do not include individual record IDs; their ordered labels and shared inputs provide the available alignment checks. No other members' models were refitted.

## Run in RStudio from the repository root
Keep the private local RF prediction CSV in MemberC_Assignment2/results/rf_test_predictions.csv. If absent, run source("MemberC_Assignment2/run_member_c.R") to fit only RF. Otherwise run source("MemberC_Assignment2/run_evaluation_only.R") to evaluate the existing predictions from all models. Required packages: readxl, ranger (for RF training). The evaluation adapter now reads A's actual GitHub output in outputs/Model_1_Logistic_Regression/predictions.csv and checks both prepared frames before adapting the column names. It was reviewed but not runtime-tested in R here. The delivered updated metrics and graphs were independently computed from the real prediction CSVs using Python analysis tools; no Python files are included.

## Results
Random Forest highest accuracy 69.21%, macro precision 68.89%, macro OvR AUC 83.61%, severe OvR AUC 91.78%. Decision Tree marginally leads macro F1 (66.6831% vs RF 66.6706%); Naive Bayes leads severe recall (70.30%). Recommend RF for overall discrimination and accuracy, but consider severe-case recall and threshold tuning on validation data if operationally important. Results are descriptive on one holdout, not clinical recommendations.

## Upload
Merge this folder with the existing MemberC_Assignment2 folder on your own branch and open a pull request. Do not replace or delete other members' paths. This package excludes individual-level RF predictions and fitted model; retain these privately for reproducibility. The GitHub package has only aggregate results and R scripts.
