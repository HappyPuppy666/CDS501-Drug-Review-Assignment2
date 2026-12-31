
# CDS501 Assignment 2 – Drug Review Dataset

## 1. Project Overview

This project focuses on analysing patient reviews of medications and predicting reported side effects using machine learning models.

The dataset contains patient ratings, perceived drug effectiveness, medical conditions, drug names, and reported side effects.

**Course:** CDS501 – Principles & Practices of Data Science & Analytics

**Institution:** Universiti Sains Malaysia (USM)

**Client:** Penang Pharmacy

## 2. Research Question

Can patient-reported severe side effects be predicted using medication ratings, perceived treatment effectiveness, and medical conditions?

## 3. Dataset

**Dataset:** Drug Review Dataset

The dataset contains 4,143 records and 10 variables.

The main variables used in this project are:

| Variable | Description | Role |
|---|---|---|
| rating | Patient medication rating | Feature |
| condition | Patient's medical condition | Feature |
| effectiveness | Perceived drug effectiveness | Feature |
| sideEffects | Reported side effects | Original target |
| urlDrugName | Drug name | Additional attribute |

## 4. Target Variable

The original `sideEffects` variable is grouped into three classes:

- Class 1: No Side Effects
- Class 2: Mild + Moderate Side Effects
- Class 3: Severe + Extremely Severe Side Effects

The new target variable is named `sideEffects_3class`.

## 5. Feature Variables

The four predictive models use the following three features:

- `rating`
- `condition`
- `effectiveness`

The drug name (`urlDrugName`) is kept as an additional attribute for data visualisation and grouping. It is not used as a predictor in the four models.

## 6. Machine Learning Models

Four classification models are planned:

1. Multinomial Logistic Regression
2. Decision Tree
3. Random Forest
4. Naive Bayes

## 7. Model Evaluation

The dataset is divided into:

- 75% Training Set
- 25% Testing Set

Stratified sampling is used to maintain the proportions of the three target classes.

Model performance is evaluated using:

- Confusion Matrix
- Accuracy
- Precision
- Recall
- F1-score
- ROC-AUC

## 8. Project Structure

```text
CDS501-Drug-Review-Assignment2/
│
├── data/
├── docs/
├── R/
├── outputs/
└── README.md
```

## 9. Team Responsibilities

This repository supports the group's CDS501 Assignment 2 work.

Member B is responsible for:
- Feature selection and data preparation
- Target variable formulation
- Decision Tree modelling
- Naive Bayes modelling
- R script documentation and organisation

## 10. Tools and Technologies

- R Programming Language
- RStudio
- GitHub
- Machine Learning Packages in R

## 11. Project Status

This project is currently under development. Model results and final findings will be added after model training and evaluation.
