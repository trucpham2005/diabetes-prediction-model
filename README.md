# Diabetes Prediction Model Comparison

A machine learning project comparing K-Nearest Neighbours (KNN), Decision Tree, and Logistic Regression models for predicting diabetes outcomes using 100,000 medical records.

## Overview

This project analyzes demographic and medical variables such as age, BMI, HbA1c level, blood glucose level, hypertension, and heart disease to identify the most effective classifier for diabetes prediction.

## Key Features

- Performed exploratory data analysis (EDA) on 100,000 observations
- Built and compared KNN, Decision Tree, and Logistic Regression models
- Applied 5-fold cross-validation and hyperparameter tuning
- Evaluated models using ROC, AUC, precision, and true positive rate
- Identified Logistic Regression as the best-performing model with an AUC of 0.961

## Technologies Used

- R
- Machine Learning
- Data Visualization
- Statistical Analysis

## Methods

- K-Nearest Neighbours (KNN)
- Decision Tree
- Logistic Regression
- Cross-Validation
- One-Hot Encoding
- Feature Standardization

## Results

| Model | AUC |
|------|------|
| Logistic Regression | 0.96071 |
| KNN | 0.93960 |
| Decision Tree | 0.83453 |
