# Total-annual-litterfall-predictor
# 🌳 Forest Litterfall Prediction Using Machine Learning (R)

This project focuses on predicting **Total Annual Litterfall (Mg/ha/year)** in forest ecosystems using environmental, climate, and forest structural characteristics.

The dataset contains **967 observations** collected from different forest ecosystems worldwide, including climate variables, tree structure metrics, and forest type information.

## Project Pipeline

### 1. Data Loading and Cleaning
- Imported the dataset using R.
- Removed unnecessary columns such as IDs and metadata fields.
- Converted character variables to numeric values.
- Removed rows with excessive missing values.

### 2. Handling Missing Values
Missing values were handled using forest-type-based imputation:
- Mean imputation for DBH, Tree Height, and Tree Density.
- Median imputation for Tree Age.

### 3. Outlier Treatment
Outliers were capped using the **Interquartile Range (IQR) method** to reduce the impact of extreme values in:
- DBH
- Height
- Tree Density

### 4. Feature Engineering
Several new ecological features were created to improve model performance:

- **Canopy Index** = Height × Tree Density  
- **Climate Index** = Mean Annual Temperature × Annual Precipitation  
- **Tree Size** = DBH × Height  
- **Leaf–Branch Ratio**

Categorical variables such as **Forest Type** were encoded using **One-Hot Encoding**.

### 5. Exploratory Data Analysis (EDA)
EDA included:
- Correlation matrix visualization.
- Scatter plots showing relationships between tree characteristics and litterfall.
- Boxplots analyzing the effect of stand origin.

## Machine Learning Models

Four regression models were implemented and compared:

1. Multiple Linear Regression  
2. Decision Tree Regression  
3. Random Forest Regression  
4. Gradient Boosting Machine (GBM)

The dataset was split into:
- **75% Training Data**
- **25% Testing Data**

## Model Evaluation

Models were evaluated using the following metrics:

- RMSE (Root Mean Squared Error)
- MAE (Mean Absolute Error)
- R² (Coefficient of Determination)

A comparison table and visualizations were generated to identify the best performing model.

## Feature Importance

Feature importance was analyzed using:

- Random Forest importance
- Gradient Boosting importance

This analysis helped identify the most influential variables affecting litterfall production.

## Additional Experiments

Different feature groups were tested to understand their impact:

- Climate features only
- Tree structural features only
- All features combined

Results showed that **both climate variables and tree characteristics significantly influence litterfall production**.

## Tools and Libraries

- R
- dplyr
- ggplot2
- corrplot
- rpart
- randomForest
- gbm

## Output

The trained models and evaluation results were saved for future use:

## Key Insights

- The final dataset contains **967 cleaned observations**.
- **15 predictive features** were used for modeling.
- Ensemble models such as **Random Forest and Gradient Boosting** achieved the best predictive performance.
- Both **climate factors and tree structural characteristics** contribute to litterfall prediction.
