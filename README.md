# Modeling Customer Acquisition Cost (CAC)

**End-to-end R pipeline** for predicting the cost of acquiring customers in retail, using Kaggle data. Delivers data profiling, preprocessing (PCA, normalization, factor collapsing), and a suite of regression models benchmarked against RMSE, MAE, and R².

---

##  Project Overview

This repository implements a robust analytical workflow to estimate **Customer Acquisition Cost (CAC)** using real-world retail data. The process includes:

- **Data Quality & Visualization**: Insightful analysis of numerical and categorical features.
- **Preprocessing**: Handling skewness via Box-Cox, normalization, PCA for feature reduction, and factor collapsing for categorical features such as `store_city`, `media_type`, etc.
- **Modeling Suite**: Performance comparison of multiple regression models:
  - Linear Regression  
  - LASSO Regression  
  - Partial Least Squares (PLS)  
  - Robust Regression  
  - Generalized Linear Model (GLM)  
  - Decision Trees (rpart)  
  - Gradient Boosting Machine (GBM)  
  - XGBoost  
- **Model Evaluation**: Metrics including RMSE, MAE, and R² assess model accuracy and reliability.


##  Prerequisites

- R (≥ 4.0)
- R packages (install via `install.packages()`):
  - `ggplot2`, `dplyr`, `caret`, `EnvStats`, `CatEncoders`, `ggpubr`, `Metrics`, `corrr`, `glmnet`, `gbm`, `rpart`, `MASS`, `xgboost`

##  How To Run

1. Clone the repository:
    ```bash
    git clone https://github.com/saijayanth41/Modeling-Cost-Prediction-on-acquiring-Customers.git
    cd Modeling-Cost-Prediction-on-acquiring-Customers/scripts
    ```

2. Open the main R script (e.g. `preprocessing_modeling.R`) and run through the pipeline:
   - Data loading
   - Preprocessing
   - Model training and evaluation

3. Explore results:
   - Visualizations → `results/figures/`
   - Model objects → `results/models/`

##  Summary of Findings

- **Best Performers**: Ensemble methods—**GBM** and **XGBoost**—delivered the strongest predictive accuracy.
- **Impact of Feature Engineering**: PCA and factor collapsing significantly reduced dimensionality and improved model stability.
- **Methodological Value**: The pipeline demonstrates best practices in normalization, skewness correction, feature reduction, and model benchmarking.

