Open `README.md` on GitHub, click the **pencil icon**, select all the old text, delete it, paste this and click **Commit changes**.

```markdown
# Motor Own Damage: Reserving, Pricing and Risk

Personal project in R and Excel. All data is synthetic.

## Business questions
1. Can the claims data be trusted?
2. How much should be reserved?
3. Is the premium adequate?
4. How bad could next year be?

## Results
| Measure | Value |
|---|---|
| Data exceptions | 15 |
| Reserve: Chain Ladder / BF | Rs 1.05 crore / Rs 1.09 crore |
| Claim size distribution | Lognormal (lowest AIC of three) |
| Actual / expected on later quarters | 1.05 |
| Average indicated premium change | +27% |
| Annual claims, 5,000 car-years: mean / 99.5% VaR | Rs 5.37 crore / Rs 6.20 crore |

## Methods
Run-off triangles, Chain Ladder, Bornhuetter-Ferguson, chi-square test,
maximum likelihood, AIC, Poisson and Gamma GLMs, compound Poisson simulation.

## How to run
Set this folder as the working directory in RStudio and source `02_analysis.R`.
It uses the MASS package. `Motor_OD_Model.xlsx` holds the Excel summary and calculator.

## Assumptions
- **Payments:** each claim is paid once, within five quarters of the accident quarter.
- **Reserving:** past development patterns continue, with no development beyond the observed period.
- **Loss ratio:** the Bornhuetter-Ferguson expected loss ratio is estimated from this data (Cape Cod approach).
- **Large claims:** claims are capped at Rs 3 lakh for modelling, and the excess is added back as a flat loading.
- **Premium:** 6% yearly claims trend for two years, 25% expenses and 5% profit.
- **Models:** claim counts are Poisson and average claim sizes are Gamma, with multiplicative rating factors.

## Limitations
- **Synthetic data:** the findings show the method, not the real market. Higher metro claim frequency was built into the data.
- **Scope:** own damage only. Third party claims settle much more slowly and need a different reserving setup.
- **Validation:** the later-quarter test is not fully independent, as development factors use all quarters.
- **Model:** no interactions between rating factors, and IDV is not used as a variable.
- **Uncertainty:** the simulation covers random variation only, not uncertainty in the estimates.
- **Time value:** reserves are not discounted.
```
