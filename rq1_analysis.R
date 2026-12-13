#* Research Question 1: Do routes that are most frequently time-inconvenient
#* have different ridership profiles (rider type, income, collegiate status)
#* than routes that are not?

library(tidyverse)

# Load cleaned data frames (ridership_transformed, otp_transformed_summary)
source("basic_characteristics.R")

#' Summarize route-level ridership demographic profiles weighted by Ride_Count
#'
#' @param ridership_df Data frame containing cleaned ridership records
#' @return A tibble with one row per route and demographic shares
summarize_route_profiles <- function(ridership_df) {
  ridership_df |>
    group_by(Route) |>
    summarise(
      total_riders      = sum(Ride_Count, na.rm = TRUE),
      pct_disabled      = sum(Ride_Count[Type == "Disabled"], na.rm = TRUE) / total_riders,
      pct_senior        = sum(Ride_Count[Type == "Senior"], na.rm = TRUE) / total_riders,
      pct_low_income    = sum(Ride_Count[Low_Income == 1], na.rm = TRUE) / total_riders,
      pct_disadvantaged = sum(Ride_Count[disadvantaged_status == "Yes"], na.rm = TRUE) / total_riders,
      pct_college       = sum(Ride_Count[College == 1], na.rm = TRUE) / total_riders,
      .groups = "drop"
    )
}

#' Join route inconvenience metrics with demographic profiles and classify top routes
#'
#' @param otp_summary_df Data frame with Route and inconv_index
#' @param route_profiles_df Data frame returned by summarize_route_profiles()
#' @param quantile_cutoff Cutoff quantile defining "most frequently time-inconvenient" routes
#' @return Merged route-level tibble for RQ1 analysis
build_rq1_dataset <- function(otp_summary_df, route_profiles_df, quantile_cutoff = 0.75) {
  merged <- inner_join(otp_summary_df, route_profiles_df, by = "Route")
  
  # Pipeline integrity check: ensure 1-to-1 route join with no duplicates
  stopifnot(nrow(merged) == n_distinct(merged$Route))
  
  cutoff <- quantile(merged$inconv_index, probs = quantile_cutoff, na.rm = TRUE)
  
  merged |>
    mutate(
      inconv_tier = ifelse(
        inconv_index >= cutoff,
        "High Inconvenience (Top 25%)",
        "Lower Inconvenience (Bottom 75%)"
      )
    )
}

#' Run Wilcoxon rank-sum tests and Spearman correlations across demographic groups
#'
#' @param rq1_df Merged route-level data frame from build_rq1_dataset()
#' @return Summary tibble of group medians, p-values, and rank correlations
analyze_rq1_profiles <- function(rq1_df) {
  demo_vars <- c("pct_disabled", "pct_senior", "pct_low_income", "pct_disadvantaged", "pct_college")
  
  results <- lapply(demo_vars, function(var) {
    w_test <- wilcox.test(rq1_df[[var]] ~ rq1_df$inconv_tier)
    c_test <- cor.test(rq1_df$inconv_index, rq1_df[[var]], method = "spearman", exact = FALSE)
    
    tibble(
      demographic      = var,
      high_tier_median = median(rq1_df[[var]][rq1_df$inconv_tier == "High Inconvenience (Top 25%)"], na.rm = TRUE),
      low_tier_median  = median(rq1_df[[var]][rq1_df$inconv_tier == "Lower Inconvenience (Bottom 75%)"], na.rm = TRUE),
      wilcox_p_value   = w_test$p.value,
      spearman_rho     = unname(c_test$estimate),
      spearman_p_value = c_test$p.value
    )
  })
  
  bind_rows(results)
}

#' Plot route demographic shares against continuous inconvenience index
#'
#' @param rq1_df Merged route-level data frame from build_rq1_dataset()
#' @return A ggplot object comparing demographic proportions across routes
plot_rq1_profiles <- function(rq1_df) {
  rq1_long <- rq1_df |>
    select(Route, inconv_index, total_riders, pct_disabled, pct_senior, pct_low_income, pct_college) |>
    pivot_longer(
      cols = starts_with("pct_"),
      names_to = "demographic",
      values_to = "proportion"
    ) |>
    mutate(
      demographic = recode(
        demographic,
        pct_disabled   = "Disabled Riders",
        pct_senior     = "Senior Riders",
        pct_low_income = "Low-Income Riders",
        pct_college    = "College Students"
      )
    )
  
  ggplot(rq1_long, aes(x = inconv_index, y = proportion, size = total_riders)) +
    geom_point(alpha = 0.7, color = "blue") +
    geom_smooth(method = "lm", se = TRUE, color = "red", show.legend = FALSE) +
    facet_wrap(~ demographic, scales = "free_y") +
    scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
    labs(
      title = "Route Time-Inconvenience Index vs. Ridership Demographics (Jan)",
      subtitle = "Point size scaled by total route boardings; red line shows linear trend",
      x = "Route Inconvenience Index (i_r = p * d_0)",
      y = "Share of Route Ridership",
      size = "Total Riders"
    ) +
    theme_minimal()
}

# --- Execute RQ1 Pipeline ---
route_profiles <- summarize_route_profiles(ridership_transformed)
rq1_data       <- build_rq1_dataset(otp_transformed_summary, route_profiles)
rq1_results    <- analyze_rq1_profiles(rq1_data)
rq1_plot       <- plot_rq1_profiles(rq1_data)

print(rq1_results)
print(rq1_plot)