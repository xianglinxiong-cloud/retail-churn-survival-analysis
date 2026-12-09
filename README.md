# From First Purchase to Customer Churn

Survival analysis of retail customer churn using Cox models with time-varying covariates, out-of-time validation and customer risk assessment in R.

**[View the full analysis report](https://xianglinxiong-cloud.github.io/retail-churn-survival-analysis/)**

## Key findings

- **Churn hazard differs from the very first purchase.** Doubling the number of distinct SKUs or the average units per SKU in the first purchase is associated with a 12.9% or 13.7% lower adjusted churn hazard, respectively.
- **Purchase history improves short-term risk prediction.** Incorporating time-varying purchasing behavior increases the 30-day AUC for existing customers from 0.561 to 0.821.


### Out-of-time performance

30-day evaluation for 711 existing customers.

| Metric | M1 | M2 |
| --- | ---: | ---: |
| AUC | 0.561 | **0.821** |
| Brier score | 0.193 | **0.124** |



## Research questions

- How is first-purchase behavior associated with time to first churn?
- How much does purchase history improve churn risk prediction?
- Which customers should be prioritized for retention, and when?

## Data and methodology

The UCI Online Retail II dataset contains approximately one million transaction line items from a UK online retailer between December 2009 and December 2011. After preprocessing, 5,852 customers are included. First churn is defined as the first occurrence of 90 consecutive days without a valid purchase.

| Model | Method | Covariates |
| --- | --- | --- |
| M1 | Cox proportional hazards model | First-purchase features |
| M2 | Cox model with time-varying covariates and selected piecewise coefficients | First-purchase features and purchase history |


## Repository structure

```text
R/           Analysis and visualization scripts
data/        Data download and software requirements
results/     Analysis output index and generated results
docs/        Full report and figures
run_all.R    Pipeline entry point
steps.R      Stage orchestration
```

## Reproduce the analysis

1. Install R and the required packages listed in [data/README.md](data/README.md).
2. Download [Online Retail II](https://archive.ics.uci.edu/dataset/502/online+retail+ii) and save the workbook as `data/raw/online_retail_II.xlsx`.
3. Run from the repository root:

```sh
Rscript --vanilla run_all.R
```


## Data source and license

Chen, D. (2012). [Online Retail II](https://doi.org/10.24432/C5CG6D). UCI Machine Learning Repository. The dataset is licensed under CC BY 4.0 and is downloaded separately.

The project code and report are released under the [MIT License](LICENSE). See [LICENSING.md](LICENSING.md) for details.
