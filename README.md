<div align="center">

# Predicting Annual Forest Litterfall

### A reproducible R workflow for comparing regression and machine-learning models

**Ain Shams University · Faculty of Computer and Information Sciences**

[Overview](#overview) · [Results](#model-results) · [Workflow](#workflow) · [Run](#run-the-analysis) · [Caveats](#interpretation-and-caveats)

</div>

---

## Overview

This project studies how geographic, climate, and forest-stand characteristics can help predict **total annual forest litterfall**. The analysis prepares the litterfall dataset, explores its distributions, trains regression models, and compares predictions on a held-out test set.

The response is Total, measured in **Mg ha⁻¹ yr⁻¹**. Predictors used in the model comparison are latitude, longitude, altitude, mean annual temperature (MAT), mean annual precipitation (MAP), stand age, forest type, and stand origin.

The repository includes the dataset and the main R analysis script. A Lasso regression extension was evaluated with cross-validation as part of the project comparison. Its code is included in this README so the reported five-model comparison can be reproduced without ambiguity.

## At a glance

- **Dataset:** 966 source rows, 20 columns
- **Rows after preprocessing:** 964
- **Split:** 70% training (674 rows), 30% test (290 rows)
- **Random seed:** 123
- **Models compared:** Linear Regression, Lasso, Support Vector Regression, Regression Tree, Random Forest
- **Best test-set model in this split:** Random Forest
- **Primary metrics:** RMSE, MAE, and test-set R²

## Model results

All models were evaluated on the same held-out test observations. RMSE and MAE are reported in Mg ha⁻¹ yr⁻¹. Lower errors and higher R² indicate better performance.

| Model | RMSE ↓ | MAE ↓ | Test R² ↑ |
|:--|--:|--:|--:|
| Linear Regression | 2.032 | 1.575 | 0.429 |
| Lasso Regression | 2.048 | 1.580 | 0.420 |
| Support Vector Regression (radial) | 1.851 | 1.385 | 0.526 |
| Pruned Regression Tree | 1.797 | 1.346 | 0.553 |
| **Random Forest** | **1.522** | **1.105** | **0.679** |

> **Result:** Random Forest had the best test metrics for this split. Lasso performed close to ordinary linear regression. These scores describe this processed dataset and split, and should not be read as proof that one model will always perform best.

## Selected figures

### Test-set predictions

The supplied plot shows Support Vector Regression predictions against observed test values. Points nearer the red identity line indicate closer predictions.

![Support Vector Regression predictions compared with observed test values](assets/svm-observed-predicted.png)

### Regression tree

The pruned tree illustrates how the model partitions observations using predictors such as forest type, latitude, temperature, precipitation, and age. Leaf values are predicted litterfall levels.

![Pruned regression tree for annual litterfall](assets/pruned-regression-tree.png)

### Random Forest predictor importance

Permutation importance measures how much prediction error increases when values for a predictor are shuffled. In this run, forest type had the largest reported %IncMSE, followed by longitude and age. Importance is predictive, not causal.

![Random Forest permutation importance](assets/random-forest-importance.png)

### Preprocessing check

The boxplot compares the distribution of total litterfall before and after preprocessing, including the outlier-capping step.

![Total litterfall distribution before and after preprocessing](assets/preprocessing-boxplot.png)

## Workflow

1. **Load the workbook.** The script reads the litterfall worksheet from the Excel file and treats empty cells, NA, #VALUE!, and NaN as missing values.
2. **Prepare columns.** It standardizes selected column names and removes IDs, source/site fields, litterfall component columns, and several measurements not used as predictors.
3. **Handle missing values.** Numeric missing values in the retained variables are replaced by their medians, then remaining incomplete rows are omitted.
4. **Cap extreme values.** For latitude, longitude, altitude, MAT, MAP, age, and Total, values beyond two IQRs from the quartiles are capped at the corresponding boundary.
5. **Remove duplicate records.** The final cleaned dataset contains 964 unique rows.
6. **Create the holdout split.** With seed 123, 70% of records are sampled for training and the remaining 30% for testing.
7. **Fit and compare models.** All five models use the same predictor set and test partition. Lasso selects its penalty by cross-validation on training observations.

### Model details

- **Linear Regression** provides an additive baseline.
- **Lasso Regression** applies an L1 penalty. Categorical predictors are indicator-coded, and cv.glmnet chooses the penalty using training data.
- **Support Vector Regression** uses an epsilon-regression model with a radial kernel and scaling.
- **Regression Tree** uses rpart with cross-validation, then is pruned using the one-standard-error rule.
- **Random Forest** uses 500 trees, mtry = 3, and permutation importance.

## Run the analysis

### 1. Install the required R packages

Run this once in R if the packages are not already installed:

~~~r
install.packages(c(
  "readxl", "e1071", "rpart", "rpart.plot",
  "randomForest", "glmnet"
))
~~~

### 2. Open the project and run the main script

Open litterfallProject.R in RStudio and run it. When prompted, select Total annual litterfall SI.xlsx. The workbook should contain the litterfall worksheet.

The main script currently runs the four baseline models (Linear Regression, Support Vector Regression, Regression Tree, and Random Forest). To run the Lasso extension as well, first run the preprocessing and split section of the main script, then run:

~~~r
library(glmnet)

allData <- rbind(litterfallTrainDt, litterfallTestDt)

lassoX <- model.matrix(
  ~ Latitude + Longitude + Altitude + MAT + MAP +
    Age + ForestType + StandOrigin,
  data = allData
)[, -1, drop = FALSE]

nTrain <- nrow(litterfallTrainDt)
lassoTrainX <- lassoX[seq_len(nTrain), , drop = FALSE]
lassoTestX <- lassoX[(nTrain + 1):nrow(lassoX), , drop = FALSE]

set.seed(123)
lassoModel <- cv.glmnet(
  x = lassoTrainX,
  y = litterfallTrainDt$Total,
  alpha = 1
)

lassoPredictions <- as.numeric(
  predict(lassoModel, newx = lassoTestX, s = "lambda.min")
)

actual <- litterfallTestDt$Total
lassoMAE <- mean(abs(actual - lassoPredictions))
lassoRMSE <- sqrt(mean((actual - lassoPredictions)^2))
lassoR2 <- 1 - sum((actual - lassoPredictions)^2) /
  sum((actual - mean(actual))^2)

c(MAE = lassoMAE, RMSE = lassoRMSE, R2 = lassoR2)
~~~

The script creates exploratory plots, model diagnostics, a pruned-tree diagram, and a Random Forest importance plot. Model metrics are printed to the R console.

## Evaluation metrics

For observed test outcomes yᵢ, predictions ŷᵢ, and observed test mean ȳ:

- **RMSE** is the square root of the mean squared prediction error. It gives relatively greater weight to larger errors.
- **MAE** is the mean absolute prediction error and is expressed in the response units.
- **Test R²** is 1 − Σᵢ(yᵢ − ŷᵢ)² / Σᵢ(yᵢ − ȳ)². It compares the model with a baseline that predicts the test-set mean. It may be negative when predictions are worse than that baseline.

## Interpretation and caveats

- The reported scores come from one random train/test split. Repeated or site-grouped validation would give a stronger view of generalization.
- Preprocessing is performed **before** the split in the current workflow. Therefore, the test predictors influence median imputation and outlier thresholds. A more rigorous evaluation should estimate these preprocessing values inside each training fold.
- The response Total is included in the outlier-capping step. This changes extreme observed test outcomes and should be considered when interpreting errors.
- Lasso cross-validation selects its penalty using training observations, while final metrics are calculated on the held-out test partition.
- Forest importance reflects the fitted model’s predictive behavior and does not establish causal effects.

## Project files

| File | Description |
|:--|:--|
| litterfallProject.R | Main preprocessing, exploration, model fitting, evaluation, and plotting workflow |
| Total annual litterfall SI.xlsx | Source workbook and litterfall worksheet |
| assets/ | Selected figures used in this README |
| Project Paper.pdf | Project report |

## Team

**Mostafa Medhat Ahmed** · **Salsabil Adel Ahmed Selim** · **Yousef Ahmed Alshafei** · **Malak Mahmoud** · **Youssef Ahmed Zaki Elbalky**

Faculty of Computer and Information Sciences, Ain Shams University, Cairo, Egypt.

---

*Prepared as a course project in Statistical Inference.*
