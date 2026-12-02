# Student Mathematics Performance Analysis and Prediction

## Project Overview
This project analyzes students' Mathematics academic performance and develops machine learning models to predict final grades (G3) using R.

## Dataset
- Dataset: Student Performance – Mathematics
- Source: UCI Machine Learning Repository
- Observations: 395 students
- Selected variables: 10 predictors and 1 target variable
- Target variable: G3 (Final Mathematics Grade)

## Methods
- Data Cleaning and Wrangling
- Exploratory Data Analysis (EDA)
- Data Visualization
- Statistical Analysis
- Multiple Linear Regression
- Support Vector Regression (SVR) with RBF Kernel
- Five-Fold Cross-Validation
- Model Evaluation

## Model Performance

| Metric | Linear Regression | SVR |
|---|---:|---:|
| RMSE | 1.76 | 1.71 |
| MAE | 1.23 | 1.23 |
| R-squared | 0.836 | 0.843 |

SVR achieved slightly better performance than Linear Regression on the test dataset.

## Repository Structure
- `Code/`: R analysis and machine learning code.
- `data/`: Dataset files.
- `Results/`: Cleaned and reshaped datasets.
- `IS6114_Data_AnalyticsProject.Rproj`: RStudio project file.

## Tools
- R and RStudio
- tidyverse
- tidymodels
- ggplot2
- kernlab

## University
Al-Imam Mohammad Ibn Saud Islamic University
