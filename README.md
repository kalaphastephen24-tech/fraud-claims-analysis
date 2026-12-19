# Insurance Claims Fraud Analysis (R and Excel)

Which motor insurance claims are fraudulent? Exploratory analysis and a logistic regression model on 1,000 claims (24.7% flagged as fraud).

## Key results
- **Major damage** claims are fraudulent 60.5% of the time, against 6.7% to 12.9% for other severities.
- Policyholders with **chess** or **cross-fit** as a hobby are fraudulent 83% and 74% of the time (every other hobby is 9% to 30%).
- Claims with neither factor: 4.2% fraud (663 claims). Major damage only: 60.5% (256). Chess/cross-fit only: 85.2% (61).
- Final model (two factors) on a **held-out 30% test set**: AUC 0.903, catches 68 of 74 fraud cases (recall 0.92), with 31 false alarms among 226 genuine claims (precision 0.69).
- Odds of fraud are about 21 times higher with major damage and about 34 times higher with a chess/cross-fit hobby.
- Adding incident type, authorities contacted, claim amount, vehicles and witnesses did not improve the model (test AUC 0.900, higher AIC), so they were dropped.

## Files
- `data/insurance_claims.csv`: input data
- `R/fraud_analysis.R`: cleaning, exploration, plots, model, test-set evaluation (base R)
- `excel/fraud_analysis.xlsx`: live summary tables and charts, model coefficients, fraud risk scorer
- `output/`: plots, coefficients, test metrics, risk segments, predictions

## Run
From the project folder: `Rscript R/fraud_analysis.R`

## Data cleaning
`?` marks a value that was not recorded, so it is treated as "Unknown". `None` in `authorities_contacted` is a real category. One row has a negative `umbrella_limit`, which looks like a data error; that column is not used.

## Limitations
- The data looks like a public or synthetic teaching dataset: the fraud pattern is unusually clean, and a hobby such as chess is not a realistic real-world fraud cause. A real insurer should not use a hobby to judge claims; it is shown here as a pattern in this data only.
- The hobby flag was chosen after looking at fraud rates across the full dataset, so the test results are probably slightly optimistic.
- The model has no interaction term, so it predicts 98% fraud when both factors are present, while only 12 of those 20 claims (60%) were fraudulent.
- Only 20 claims have both factors, and the model's four possible scores mean the 0.3 and 0.5 thresholds give identical results.
- Results only describe this sample; they say nothing about causes.
