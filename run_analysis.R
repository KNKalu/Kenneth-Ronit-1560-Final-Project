library(tidyverse)

# Load cleaned data frames (ridership_transformed, otp_transformed_summary)
source("basic_characteristics.R")

# Load RQ1, RQ2, and RQ3 function definitions
source("rq1_analysis.R")
source("rq2_analysis.R")
source("rq3_analysis.R")

# Execute RQ1 Pipeline
route_profiles <- summarize_route_profiles(ridership_transformed)
rq1_data       <- build_rq1_dataset(otp_transformed_summary, route_profiles)
rq1_results    <- analyze_rq1_profiles(rq1_data)
rq1_plot       <- plot_rq1_profiles(rq1_data)

print(rq1_results)
print(rq1_plot)


# Load and Run RQ2 Pipeline
rq2_data <- build_rq2_dataset(otp_transformed, ridership_transformed)
factor_analysis_prep <- generate_number_of_factors(predictor_names, 
                                        categorical_inconvenience, 
                                        numerical_inconvenience, 
                                        rq2_data)
factor_analysis <- conduct_factor_analysis(factor_analysis_prep$factors, 
                                           factor_analysis_prep$fa_data)
logistic_regression <- conduct_factor_logistic_regression(
  inconv_categorical,
  factor_analysis_prep$factor_dataset,
  )
print(logistic_regression$summary)
print(logistic_regression$rocplot)

linear_regression <- conduct_linear_factor_analysis(
  inconv_index,
  factor_analysis_prep$factor_dataset
)
print(linear_regression$summary)
print(linear_regression$prediction_plot)
print(linear_regression$residual_plot)


# Load and run RQ3 Pipeline
source("rq3_analysis.R")

rq3_data    <- build_rq3_dataset(otp_transformed_summary, ridership_transformed)
rq3_results <- analyze_rq3_cuts(rq3_data)
rq3_plot    <- plot_rq3_cuts(rq3_data)

print(rq3_results)
print(rq3_plot)