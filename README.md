# Motor Insurance Pricing: Frequency–Severity GLM
Pure premium model for French motor third-party liability insurance
(freMTPL2 data), built with Poisson and Gamma GLMs.

## Key findings
- Highest predicted-risk decile had 5.89x the actual claim frequency of the
  lowest decile on a held-out test set (0.185 vs 0.0314 claims per policy-year).
- Severity GLMs with rating factors did not beat an intercept-only model out of
  sample, so severity was set to a constant; risk differentiation comes from frequency.
- Total predicted vs actual claim cost on test: ratio of 0.943 .
- One business sentence, "Drivers aged 18–20 have a predicted pure premium **3.42x** the portfolio average (493 EUR vs ~144 EUR/policy-year).

## Data
- freMTPL2freq: policy-level data (~678k policies)
- freMTPL2sev: claim-level amounts
- Source: OpenML (data id 41,214 and 41,215)

## Data cleaning
- Removed 195 claim rows (6 policies, 1.30% of claim amount) with no matching policy
- 9,117 policies have ClaimNb in freq that does not match claims in sev
  (~9,658 claims with no amount); claim count redefined as claims with a recorded amount
- Capped Exposure at 1 (1,224 rows) and claim count at 4 (8 rows)
- Capped claim amounts at the 99.9th percentile (152,223.2; 14.8% of total amount)
- 80/20 train/test split at policy level (seed 2026), shared by both models

## Methods
1. EDA (frequency and severity separately)
2. Frequency: Poisson GLM, log link, offset(log(Exposure))
3. Severity: Gamma GLM (log link), weights = claim count
4. Pure premium = expected claim count x severity

## Results
### Frequency model
| Model | Predictors | AIC | Test mean deviance |
|---|---|---|---|
| m0 | Intercept only | 177,428 | 0.2535 |
| m1 | DrivAge, BonusMalus, VehAge | 172,274 | 0.2448 |
| m2 | m1 + VehPower, VehGas, Area, Density, VehBrand, Region | 171,332 | 0.2429 |

m2 selected. Pearson dispersion 1.67 (mild overdispersion): quasi-Poisson SEs used
to judge significance.


![Frequency lift](figures/lift_freq.png)


![Actual vs predicted by driver age](figures/actual_vs_pred_age.png)


### Severity model
Weighted Gamma deviance on test: 1.351 (intercept only) vs 1.351-1.395 for models
with covariates (weighted RMSE also unchanged). Constant severity used: 1952.57 EUR.

### Pure premium
- Predicted vs actual total claim cost (test, capped): 0.943
- Predicted total claim cost on the test set was about 5.7% below actual
- Lift (highest vs lowest decile, actual cost): 5.196x 


![Pure premium lift](figures/lift_pure_premium.png)


## Limitations
- Severity is a constant, so pure premium relativities equal frequency relativities
- Claim amounts capped at the 99.9th percentile; a large-loss loading
  (about 1.2136x) would be needed for real pricing
- Decile predictions are within about 16% of actual; deciles 8-9 under-predicted
  (possible non-linearity or interactions not modelled)
- French market data; pure premium excludes expenses, commission, profit and reinsurance
## How to run
Requires R and the tidyverse and skimr packages. Download freMTPL2freq/freMTPL2sev
from OpenML, then run the scripts in order:
01_eda_freq.R, 02_eda_sev.R, 03_reconcile_and_prepare.R, 04_model_freq.R,
05_model_sev.R, 06_pure_premium.R 

## Author
Dakanda Sittichai, Actuarial Science, Thammasat University