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

-
