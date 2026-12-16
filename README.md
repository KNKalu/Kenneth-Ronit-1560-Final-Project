# Kenneth-Ronit-1560-Final-Project
(new) Final Project repo for Kenneth Kalu &amp; Ronit Chakraborty
# STAT-1560-Final-Project

## RIPTA Transit Reliability, Rider Demographics & September 2025 Service Cuts

**Authors:** Kenneth Kalu & Ronit Chakraborty  

## Overview

This repository is centered around an end-to-end R analysis pipeline that evaluates bus schedule reliability across the Rhode Island Public Transit Authority (RIPTA) network using a route-level **Time-Inconvenience Index** (I_r = p*d_0, combining off-schedule arrival frequency and average delay magnitude) to answer three connected research questions:

1. **RQ1 (Ridership Demographics):** *Do routes that are most frequently time-inconvenient have different ridership profiles (disabled, senior, low-income, disadvantaged, or college riders) than routes that are not?*
2. **RQ2 (Transit Equity):** *How do route-level schedule delays and rider inconvenience distribute across disadvantaged rider populations?*
3. **RQ3 (September 2025 Service Cuts):** *What connection exists between pre-cut January time inconvenience and RIPTA's September 27, 2025 service cuts?*

Through non-parametric hypothesis testing, rank correlations, and reproducible `testthat` validation, this project examines whether baseline schedule delays disproportionately burden disadvantaged riders or explain which routes were targeted during RIPTA's 2025 budget cuts.

## Packages Required

The following packages are required to run the code in this repository: `tidyverse`, `dplyr`, `ggplot2`, `stringr`, `scales`, `testthat`.

Install them once and they will load automatically:
```r
install.packages(c("tidyverse", "dplyr", "ggplot2", "stringr", "scales", "testthat"))
```
## Data

- `otp_simulated_january.csv`
  - A simulated pre-cut January stop-level on-time performance (OTP) dataset covering active Rhode Island Public Transit Authority (RIPTA) bus routes, including scheduled vs. actual arrival delays (`Delay_Sec`). Basis for calculating each route's off-schedule proportion ($p$, where $|\text{Delay\_Sec}| \ge 300\text{s}$), mean absolute delay ($d_0$), and Time-Inconvenience Index ($I_r = p \cdot d_0$).
  - Source: Provided STAT 1560 course dataset (simulated pre-cut January RIPTA OTP records; excluded from version control via `.gitignore`).
- `ridership_simulated_january.csv`
  - A simulated pre-cut January passenger boarding dataset disaggregated by route, rider type (`Disabled`, `Senior`, `Regular`), income status (`Low_Income`), disadvantaged status (`disadvantaged_status`), collegiate status (`College`), and boarding counts (`Ride_Count`). Basis for calculating ridership-weighted route demographic shares and total route ridership.
  - Source: Provided STAT 1560 course dataset (simulated pre-cut January RIPTA ridership records; excluded from version control via `.gitignore`).
- **September 27, 2025 RIPTA Service Cuts Classification (`get_ripta_2025_cuts()`)**
  - A route-level classification table encoding RIPTA's September 27, 2025 service reductions across 45 affected routes (`No Cut`, `Frequency/Span Cut`, `Weekend/Segment Cut`, and `Full Elimination`). Basis for testing whether pre-cut route inconvenience differed across service-cut tiers in RQ3.

## Repository Structure

```text
├── README.md                  <- project overview and usage instructions
├── .gitignore                 <- excludes raw CSV files from GitHub
├── basic_characteristics.R    <- cleans OTP & ridership CSVs and computes route inconv_index
├── rq1_analysis.R             <- demographic profile summaries, tests, and plots (RQ1)
├── rq2_analysis.R             <- route-level equity summaries, tests, and plots (RQ2)
├── rq3_analysis.R             <- Sept 2025 service cut mapping, tests, and plots (RQ3)
├── run_analysis.R             <- runs RQ1, RQ2, and RQ3 end-to-end and prints results/plots
└── tests/                     <- automated testthat unit tests (test_rq1.R, test_rq2.R, test_rq3.R)
```
## Short Demo / Basic Structure

```r
source("basic_characteristics.R") # cleans data and computes route inconv_index
source("rq1_analysis.R")          # loads RQ1 demographic functions
source("rq3_analysis.R")          # loads RQ3 Sept 2025 cut functions

route_profiles <- summarize_route_profiles(ridership_transformed)
rq1_results    <- analyze_rq1_profiles(build_rq1_dataset(otp_transformed_summary, route_profiles))
rq3_results    <- analyze_rq3_cuts(build_rq3_dataset(otp_transformed_summary, ridership_transformed))
```

## Script Summaries

- **`basic_characteristics.R`**: Imports raw January OTP and ridership CSVs, flags off-schedule arrivals ($|\text{Delay\_Sec}| \ge 300\text{s}$), and builds `otp_transformed_summary` and `ridership_transformed`.
- **`rq1_analysis.R`**: Weights route demographic shares by `Ride_Count`, splits routes at the 75th percentile of `inconv_index`, and runs Wilcoxon and Spearman tests (`summarize_route_profiles()`, `build_rq1_dataset()`, `analyze_rq1_profiles()`, `plot_rq1_profiles()`).
- **`rq2_analysis.R`**: Evaluates route-level equity distributions and disadvantaged ridership relationships across schedule inconvenience.
- **`rq3_analysis.R`**: Classifies routes into RIPTA's Sept 27, 2025 cut tiers (`No Cut`, `Frequency/Span Cut`, `Weekend/Segment Cut`, `Full Elimination`), enforces join guards via `stopifnot()`, and runs Wilcoxon, Kruskal-Wallis, and Spearman tests (`get_ripta_2025_cuts()`, `build_rq3_dataset()`, `analyze_rq3_cuts()`, `plot_rq3_cuts()`).
- **`run_analysis.R`**: Sources all scripts and executes the full RQ1–RQ3 pipeline end-to-end.
- **`tests/`**: Automated `testthat` suite (`testthat::test_dir("tests")`) verifying weighted demographic math, route name normalization (`"01"` $\rightarrow$ `"1"`), `stopifnot()` duplicate/unmatched guards, exact medians, and valid $p$-value/$\rho$ bounds.

## Modeling Decisions and Assumptions

- *Weighted ridership shares.* Demographic percentages are weighted by `Ride_Count` rather than raw row counts because each row represents multiple passenger boardings.
- *Non-parametric rank tests.* Because route `inconv_index` values are skewed ($n = 57$ routes) and `cut_rank` is ordinal (`0–3`), Wilcoxon rank-sum, Kruskal-Wallis, and Spearman correlation tests are used.
- *Pre-cut baseline scope.* Both CSVs capture pre-cut January operations prior to September 27, 2025, reflecting observed boardings rather than post-cut OTP logs or deterred riders.

## Results and Recommendation

- **RQ1 & RQ2:** Disadvantaged rider shares showed no statistically significant increase on high-inconvenience routes (p > 0.05), consistent with selection bias among riders avoiding unreliable routes.
- **RQ3:** Cut routes (n = 45, median I_r = 113.53) had significantly lower pre-cut inconvenience than uncut routes (n = 12, median I_r = 252.61; Wilcoxon p = 0.0112, Kruskal-Wallis p = 0.0368, Spearman rho = -0.344, p = 0.0088), indicating cuts prioritized budget savings on lower-ridership express/weekend routes rather than congested urban corridors.
- **Recommendation:** Pair ridership-per-hour targets with post-cut stop-level OTP monitoring so service reductions do not concentrate crowding and cascade delays onto core urban routes.

## References

- Save RIPTA Coalition. (2026, January). *Save RIPTA Service Cuts Impact Report*.
- Rhode Island Public Transit Authority (RIPTA). (2025). *September 27, 2025 Service Changes & Route Adjustments*.



