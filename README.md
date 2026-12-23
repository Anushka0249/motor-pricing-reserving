# Motor Own Damage: Reserving and Pricing Study

Personal project in R and Excel. All data is synthetic.

## Business questions
1. Can the claims data be trusted?
2. How much should be reserved for unpaid claims?
3. Is the current premium adequate, and for which segments?

## Results
| Measure | Value |
|---|---|
| Data exceptions found | 15 |
| Chain Ladder reserve | Rs 1.05 crore |
| Bornhuetter-Ferguson (Cape Cod loss ratio) reserve | Rs 1.09 crore |
| Mack standard error | Rs 0.27 crore |
| Ultimate loss ratio | 80.1% |
| Actual / expected on holdout quarters | 1.05 |
| Average indicated premium change | +27% |

Metro segments need about 40% to 48% more premium, non-metro about 10% to 16%.

## Method
Reconciliation, paid triangle, Chain Ladder, Bornhuetter-Ferguson, Mack,
Poisson and Gamma GLMs, large loss capping, holdout test, exposure curve.

## How to run
Put all files in one folder and set it as the working directory in RStudio.
Source `01_create_data.R`, then `02_analysis.R`. No packages needed.
`Motor_OD_Model.xlsx` holds the reserving formulas, summary and premium calculator.
It is a snapshot and does not update when the CSV files change.

## Assumptions and limitations
Synthetic data. One payment per claim. Trend 6% a year for 2 years, expenses 25%,
profit 5%, large loss cap Rs 3 lakh. No model for reporting delay separate from
payment delay, no interactions in the GLM, no discounting.
