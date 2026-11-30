# Bayesian Spatiotemporal Hierarchical Model for Mpox in the United States

Code for modelling and forecasting weekly Mpox case counts across U.S. jurisdictions using a Bayesian hierarchical spatiotemporal model fitted with [R-INLA](https://www.r-inla.org/).

The main workflow trains on 2022–2023 surveillance data and produces **rolling one-week-ahead forecasts for 2024**, refitting the model each week as new data become available.

## Model overview

Weekly case counts for each jurisdiction are modelled as Poisson:

```
Cases[i,t] ~ Poisson(E[i,t] * RR[i,t])
log(RR[i,t]) = intercept + BYM[i] + RW1[t] + IID[t] + IID[i,t]
```

| Component | INLA specification | Purpose |
|---|---|---|
| `E[i,t]` | `E = Ei` (offset) | Expected cases given the MSM population of jurisdiction *i* and the national weekly rate |
| Spatial effect | `f(State_ID, model = "bym", graph = ...)` | Spatially structured + unstructured variation between jurisdictions |
| Temporal trend | `f(Week_Number, model = "rw1")` | Smooth national temporal trend |
| Temporal noise | `f(Week_Number1, model = "iid")` | Week-level unstructured variation |
| Interaction | `f(State_ID_Week_Number, model = "iid")` | Jurisdiction-by-week unstructured interaction |

Hyperpriors on all precision parameters are Gamma(0.001, 0.001).

### Expected counts

The expected count is based on the men who have sex with men (MSM) population of each jurisdiction:

```
us_weekly_rate[t] = total US cases in week t / total US MSM population
E[i,t]            = us_weekly_rate[t] * MSM_Population[i]
```

For forecast weeks, where the current week's national total is unknown, the most recent observed `Ei` for each jurisdiction is carried forward.

### Forecasting procedure

For each week *w* in 2024:

1. Training data = all of 2022–2023 plus 2024 weeks before *w*.
2. Cases for week *w* are set to `NA`.
3. The INLA model is refitted and the posterior of the linear predictor for week *w* is extracted.
4. Predicted cases = `exp(linear predictor) * Ei`, with 95% credible intervals from the 2.5% and 97.5% quantiles.

Forecasts are evaluated against observed cases using RMSE and visualised as faceted observed-vs-predicted plots by jurisdiction.

## Repository structure

| File / folder | Description |
|---|---|
| `3_EXPECTED_VALUE_MSM.R` | Builds MSM population table and computes expected cases (`Ei`) per jurisdiction and week |
| `4_ADJACENCY_MATRIX_USA.R` | Builds the adjacency / spatial graph used by the BYM model |
| `I_INLA_MODEL.R` | Initial INLA model |
| `1_SPATIAL_MODEL_INLA_US_PRED.R` | **Main script.** Rolling weekly forecasts for 2024 across all U.S. jurisdictions |
| `II_SPATIAL_MODEL_INLA_SD_PRED.R` | Forecasting model for San Diego |
| `5_SPATIAL_MODEL_TOP_24.R` | Spatial model for the top 24 jurisdictions |
| `2_LAGGED_SPATIOTEMPORAL_MODEL.R` | Lagged spatiotemporal model |
| `2_STATE_CONNECTIVITY.R` | State connectivity / mobility analysis |
| `2_CORRELATION_SPATIAL_RISK.R`, `2A_CORRELATION_2024_SPATIAL_RISK.R` | Correlation analyses of spatial risk |
| `demographics_msm.R` | MSM demographic data and processing |
| `2022_FORECASTS/` | Forecast outputs / figures for 2022 |
| `ACF_LAGS/` | Autocorrelation and lag analysis |
| `CORRELATIONS/` | Correlation outputs |
| `RELATIVE_RISK/` | Relative risk estimates and maps |
| `RISK_CLASSIFIER_MODEL/` | Risk classification model |

> Please check and edit the descriptions above to match what each script actually does.

## Requirements

- R (>= 4.x)
- Packages: `INLA`, `dplyr`, `stringr`, `ggplot2`, `viridis`

INLA is not on CRAN. Install it with:

```r
install.packages("INLA", repos = c(getOption("repos"),
                 INLA = "https://inla.r-inla-download.org/R/stable"), dep = TRUE)
```

## Data

The scripts expect the following (not included in this repository):

- Weekly Mpox case counts by U.S. jurisdiction (50 states, DC, Puerto Rico, plus New York City, Philadelphia, Los Angeles and San Diego), 2022–2024
- MSM population estimates by jurisdiction
- A spatial adjacency graph (`scaled_adj_cities`), optionally derived from 2019 mobility data

The processed analysis dataset is saved as `data_mpox_with_msm.rds` by `3_EXPECTED_VALUE_MSM.R` and loaded by the modelling scripts.

## Usage

1. Clone the repository:
   ```bash
   git clone https://github.com/hanmacrad2/Bayesian_spatiotemporal_hierarchical_model_Mpox.git
   ```
2. Edit the file paths at the top of each script (`DATA_FINAL_FOLDER`, `RESULTS_FOLDER`) to point to your local data and output directories.
3. Run the scripts in order:
   1. `3_EXPECTED_VALUE_MSM.R` (prepare data and expected counts)
   2. `4_ADJACENCY_MATRIX_USA.R` (build the spatial graph)
   3. `1_SPATIAL_MODEL_INLA_US_PRED.R` (fit and forecast)

Outputs (RDS and CSV of observed vs predicted cases with 95% credible intervals) are written to `RESULTS_FOLDER`.

## Notes

- The weekly refit loop fits one INLA model per forecast week, so full runs can take a while.
- Scripts currently contain hard-coded local paths and need to be edited before running elsewhere.

## Author

Hannah Craddock ([@hanmacrad2](https://github.com/hanmacrad2))

## License

*Add a license (e.g. MIT) if you want others to reuse this code.*

## Citation

*Add a citation or link to the associated paper or preprint here, if applicable.*
