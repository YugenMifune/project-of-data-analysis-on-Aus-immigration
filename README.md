# project-of-data-analysis-on-Aus-immigration
Its for the course: data science micro.

## State-by-state single regressions

Run from the repository root (needs R with readxl, dplyr, tidyr, stringr, lubridate, purrr, readr, ggplot2, sandwich):

```sh
Rscript R/01_build_state_quarter.R   # raw-data/ -> data/state_quarter.csv
Rscript R/02_single_regressions.R    # -> output/single_regressions*.csv, output/single_regressions.png
```

- `R/00_abs_helpers.R` reads any ABS time-series workbook (also inside the raw zips) into long format.
- `R/01_build_state_quarter.R` builds one row per state and quarter for NSW, VIC, QLD, SA, WA and TAS (ACT and NT left out).
  - Outcome: quarterly change in log real mean dwelling price x100 (ABS 6432.0, deflated by the capital-city CPI).
  - Drivers: net overseas migration over the past 4 quarters as % of population (3101.0), year-ended wage price index growth (6345.0), dwelling approvals per 1,000 people (8731.0, seasonally adjusted). Unemployment rate and employment growth (6202.0 Table 12) are added automatically once `raw-data/abs-6202-labour-force/6202012.xlsx` is downloaded.
- `R/02_single_regressions.R` fits `dlog_real_price[t] ~ driver[t-k]` separately for each state, driver and lag k = 1..4, and reports coefficient, OLS and Newey-West standard errors, p-value, R², N and the effect of a one-standard-deviation move in the driver.

These are bivariate correlations with no controls, so the coefficients are not causal effects.
