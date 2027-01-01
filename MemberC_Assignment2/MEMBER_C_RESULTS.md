# Assignment 2 — Member C verified data split

We used a stratified 75% training and 25% testing partition, with seed 501. The split uses 4,143 unique record IDs from the original dataset, which has 10 attributes and one missing condition. The same split_manifest.csv must be shared with all group members.

| Target class | Training | Test | Total |
|---|---:|---:|---:|
| No side effects | 898 | 300 | 1,198 |
| Mild + moderate | 1,649 | 550 | 2,199 |
| Severe + extremely severe | 560 | 186 | 746 |
| Total | 3,107 | 1,036 | 4,143 |

Predictors: rating, effectiveness and condition. The target is the three-class side-effects label. Drug name and review text are excluded from modeling.

## Random Forest
Our R script uses five-fold stratified cross-validation to tune 150/300 trees, square-root/half the encoded features, and minimum node sizes 2/5. It selects the setting with the highest mean macro F1 on training folds and refits on the full training set, before evaluation on the untouched test partition.

RF hyperparameters and R test accuracy: **pending R execution**. No results for the other models are provided until the teammates deliver their predictions. Their model training is not part of Member C's contribution. This avoids presenting independent benchmark models as team results.

## Audit checklist
- Shared manifest: verified against the actual uploaded dataset.
- Test set isolated from model tuning.
- Random Forest: R training and cold-run reproducibility still pending.
- Other model metrics: pending teammate predictions.
