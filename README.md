# Modeling PM2.5 Concentrations in La Florida Using Regression

This repository contains the project developed for **EYP230I**, focused on modeling and predicting daily **PM2.5 concentrations** in the commune of **La Florida, Santiago, Chile**, using meteorological variables and temporal information.

The project investigates the relationship between fine particulate matter and atmospheric conditions, while evaluating the predictive performance and statistical assumptions of a regression model.

## Project Overview

Fine particulate matter (**PM2.5**) is one of the main atmospheric pollutants affecting central and southern Chile. Due to its small particle size, high concentrations can have significant impacts on human health.

This project aims to develop a statistical model capable of explaining and predicting the daily behavior of PM2.5 concentrations in La Florida using meteorological variables and temporal dependencies.

The analysis uses daily measurements of PM2.5 and meteorological variables obtained from **SINCA (Sistema de Información Nacional de Calidad del Aire)**. Several transformations and auxiliary variables are introduced to improve the model and account for temporal behavior.

## Objectives

The main objectives of the project are:

* Model the daily behavior of PM2.5 concentrations in La Florida.
* Identify meteorological variables associated with PM2.5 levels.
* Incorporate temporal dependencies into the regression model.
* Evaluate the model's predictive performance on future observations.
* Assess the statistical assumptions underlying the regression model.
* Compare candidate models using **AIC** and **BIC**.
* Address potential issues such as heteroscedasticity and autocorrelation through robust methods.

### Modeling Pipeline

```text
Raw SINCA Data
      │
      ▼
Data Cleaning & Preparation
      │
      ├── Angular Variable Transformations
      ├── Temporal Variables
      ├── Lagged Variables
      └── Box-Cox Transformation
      │
      ▼
Train / Test / Future Validation Split
      │
      ▼
Candidate Regression Models
      │
      ▼
Stepwise Variable Selection
      │
      ├── AIC
      └── BIC
      │
      ▼
Model Diagnostics
      │
      ├── Normality
      ├── Homoscedasticity
      ├── Autocorrelation
      └── Multicollinearity
      │
      ▼
Robust Correction
      │
      ▼
Final Model & Future Predictions
```

## Model Evaluation

The final model is evaluated both in terms of predictive performance and the validity of its statistical assumptions.

The following diagnostic tests are considered:

* **Kolmogorov-Smirnov and Jarque-Bera tests** for residual normality.
* **Breusch-Pagan test** for homoscedasticity.
* **Durbin-Watson and Ljung-Box tests** for autocorrelation.
* **Variance Inflation Factor (VIF)** for multicollinearity.

The analysis shows that some of the classical regression assumptions are not fully satisfied. Nevertheless, the residuals remain relatively small and exhibit behavior broadly consistent with the model's predictions. Robust corrections are therefore considered when performing inference.

## Repository Structure

```text
.
├── <project_report>.pdf
├── <analysis_code>
└── README.md
```

### Files

* **Project report (`.pdf`)** — Summary of the project, including the motivation, data preparation, methodology, statistical analysis, results, and conclusions.
* **Code** — Scripts/notebooks used for data processing, model construction, statistical analysis, and visualization.
* **`README.md`** — Repository documentation.

## Authors

**Manuel Irarrazaval**
**Diego Pérez**
**Romina Pulgarés**

Course: **EYP230I**
Instructor: **Ricardo Olea**
Pontificia Universidad Católica de Chile
