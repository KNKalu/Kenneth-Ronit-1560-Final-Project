library(tidyverse)

# Load cleaned data frames (ridership_transformed, otp_transformed_summary)
source("basic_characteristics.R")

# Load RQ1 function definitions
source("rq1_analysis.R")

# Execute RQ1 Pipeline
route_profiles <- summarize_route_profiles(ridership_transformed)
rq1_data       <- build_rq1_dataset(otp_transformed_summary, route_profiles)
rq1_results    <- analyze_rq1_profiles(rq1_data)
rq1_plot       <- plot_rq1_profiles(rq1_data)

print(rq1_results)
print(rq1_plot)