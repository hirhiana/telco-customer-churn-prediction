# Telco Customer Churn Prediction

Group case study for **GBA 6210 Data Mining for Business Analytics** (M.S. Business Analytics, Cal Poly Pomona, Spring 2026). The goal: predict which telecom customers are likely to churn so a retention campaign can target them first.

## Data

[Telco Customer Churn](https://www.kaggle.com/datasets/blastchar/telco-customer-churn) (IBM sample data, via Kaggle): 7,043 customers with demographics, account details (contract, tenure, payment method, charges), subscribed services, and whether they churned. About 73% of customers did not churn, so a model must beat ~73% accuracy to add value.

## Approach

1. **Data exploration** of all 20 variables and their relationship with churn
2. **Data preprocessing** (type conversion, missing `TotalCharges`, dummy variables)
3. **Segmentation** with k-means clustering on tenure and total charges
4. **Manual 10-fold cross-validation**, written from scratch (`sample`, `setdiff`, `rbind` in a loop), so every customer is used for validation exactly once
5. **Three classifiers**: logistic regression (stepwise AIC), decision tree (`rpart`), and k-nearest neighbors (`FNN`)
6. **Evaluation** with accuracy, sensitivity, specificity, precision, FDR, FOR, ROC/AUC, and lift charts

## Results (validation, mean of 10 folds)

| Metric | Logistic Regression | Decision Tree | k-NN |
|---|---|---|---|
| Accuracy | 0.763 | 0.788 | 0.767 |
| Sensitivity (churners caught) | **0.762** | 0.440 | 0.522 |
| Specificity | 0.762 | 0.914 | 0.856 |
| Precision | 0.540 | 0.666 | 0.568 |

- **Logistic regression is the recommended model.** The decision tree has the highest accuracy but misses more than half of actual churners. Logistic regression catches about 76% of them and has the highest ROC curve and lift, which matters most for a retention campaign.
- Training and validation scores are close for all three models, so none of them overfit.
- **New customers churn most.** The k-means segment with low tenure and low total charges churns at 39.7%, versus 12.8% for long-tenure, high-value customers.
- Key churn drivers in the final model include contract type, internet service, tenure, payment method, paperless billing, online security, and tech support.

## Files

| File | What it is |
|---|---|
| `telco_churn_analysis.R` | Full R code: exploration, preprocessing, clustering, cross-validation, models, evaluation |
| `Group7_Telco_Churn_Report.pdf` | Final group report with all tables and charts |

## How to run

1. Download `WA_Fn-UseC_-Telco-Customer-Churn.csv` from the Kaggle link above and save it as `Telco-Customer-Churn.csv` next to the script.
2. In R, install the packages: `install.packages(c("lsr", "ggplot2", "caret", "rpart", "rpart.plot", "e1071", "FNN", "pROC", "moments"))`
3. Run `telco_churn_analysis.R`.

## Team (Group 7)

Ghalib Algamish, Bianca Louise Del Castillo, Rhiana Le, Ja Lu Mai, Sara Roldan Calderon

**My role (Rhiana Le):** model evaluation, which covers the 10-fold cross-validation results, the comparison of the three models (ROC/AUC, lift charts, overfitting check), and the recommendation of logistic regression. I also contributed to data exploration. Section authors are listed in the report.

Course: GBA 6210, Dr. Shuo Zeng. Shared with the team's agreement.
