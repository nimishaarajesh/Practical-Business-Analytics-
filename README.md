# Diabetes Prediction | Practical Business Analytics

## Project Overview

This project explores diabetes prediction using statistical analysis and machine learning techniques in R. The objective was to analyse demographic and clinical characteristics, identify factors associated with diabetes, and evaluate classification models to predict diabetes status.

The project was completed as part of the Practical Business Analytics coursework.

## Business Objective

The analysis aims to explore how patient characteristics and clinical measurements can support diabetes risk prediction. Potential applications include:

- Supporting earlier identification of individuals who may be at risk.
- Helping healthcare professionals understand relevant risk indicators.
- Supporting preventative healthcare planning and resource allocation.
- Exploring how predictive analytics can contribute to more informed healthcare decisions.

*This is an academic predictive modelling project, not a clinically validated diagnostic tool.*

## Dataset

- **Source:** [Kaggle – Diabetes Prediction Dataset](https://www.kaggle.com/datasets/iammustafatz/diabetes-prediction-dataset/data)
- **Original size:** 100,000 records
- **Features:** 8 input variables and 1 target variable.
- **Target:** Diabetes status (binary classification).

### Features analysed

| Category | Variables |
|---|---|
| Demographic | Age, Gender |
| Medical history | Hypertension, Heart Disease |
| Lifestyle | Smoking History |
| Clinical measurements | BMI, HbA1c Level, Blood Glucose Level |
| Target | Diabetes |

## Analytical Approach

### 1. Data Understanding & Exploratory Analysis

- Imported and examined the dataset using R.
- Reviewed data dimensions, summaries and variable distributions.
- Explored relationships between diabetes status and demographic and clinical variables.
- Used visualisations and correlation analysis to investigate patterns.
- Examined feature importance to understand the relative predictive contribution of variables.

### 2. Data Preprocessing

- Checked for missing values; none were identified.
- Identified and removed 3,854 duplicate records, leaving 96,146 records.
- Investigated outliers using the Interquartile Range (IQR) method.
- Examined class imbalance in the target variable.
- Applied oversampling to address the minority-class imbalance while retaining the original observations.
- Created a reduced-feature dataset using an impact threshold for comparison with the original dataset.

### 3. Machine Learning Models

Six classification algorithms were evaluated:

- Logistic Regression
- Random Forest
- Decision Tree
- Naive Bayes
- Support Vector Machine (SVM)
- K-Nearest Neighbours (KNN)

The models were evaluated across the original and reduced-feature datasets.

### 4. Model Evaluation

Performance was assessed using:

- Accuracy
- Precision
- Recall
- F1-score
- Area Under the ROC Curve (AUC)

The project compared model performance across both datasets to understand the impact of feature selection and the differences between classification approaches.

## Results & Findings

Based on the reported model comparison:

- Logistic Regression achieved the highest reported AUC of 0.9594 across both dataset configurations.
- Random Forest and Decision Tree achieved F1-scores of approximately 0.985.
- Decision Tree achieved a reported recall of 1.00, although this warranted consideration of potential overfitting.
- The reduced-feature dataset produced broadly comparable results to the original dataset.
- Logistic Regression was selected as the preferred model in the project conclusion, considering its reported AUC, performance consistency, interpretability and computational simplicity.

## My Individual Contribution – Nimisha Rajesh

My primary contribution focused on data preprocessing, dataset preparation and Decision Tree modelling.

- Identified class imbalance in the target variable, with an approximately 9.8:1 imbalance ratio.
- Applied oversampling to improve minority-class representation while preserving the original dataset observations.
- Investigated outliers across six features using the Interquartile Range (IQR) method and handled the identified outliers.
- Contributed to the preparation of the original and reduced-feature datasets based on the feature-impact threshold.
- Studied and implemented the Decision Tree classification algorithm on both datasets.
- Evaluated model performance using accuracy and other classification metrics, comparing the results against Logistic Regression.

## Tools & Technologies

- **Programming:** R
- **Analytics:** Exploratory Data Analysis, Statistical Analysis
- **Data Preparation:** Data Cleaning, Duplicate Handling, Outlier Detection, Class Imbalance Treatment, Oversampling
- **Machine Learning:** Logistic Regression, Random Forest, Decision Tree, Naive Bayes, SVM, KNN
- **Evaluation:** Accuracy, Precision, Recall, F1-score, ROC-AUC

## Repository Contents

- `COMM053_GROUP16_Rscript.R` – R analysis and modelling script
- `diabetes_prediction_dataset.csv` – Dataset used in the project
- `COMM053_GROUP16_REPORT.pdf` – Detailed project report

---

*Academic group project – Practical Business Analytics.*
