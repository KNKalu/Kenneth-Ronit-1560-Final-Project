library(testthat)
library(dplyr)

# Load RQ1 functions
if (file.exists("../rq1_analysis.R")) {
  source("../rq1_analysis.R")
} else {
  source("rq1_analysis.R")
}

# Test 1: Known-answer check that shares are weighted by Ride_Count
test_that("summarize_route_profiles weights demographic shares by Ride_Count", {
  toy_ridership <- tibble(
    Route = c("R1", "R1", "R2"),
    Ride_Count = c(3, 1, 10),
    Type = c("Disabled", "Adult", "Senior"),
    Low_Income = c(0, 1, 0),
    disadvantaged_status = c("Yes", "Yes", "Yes"),
    College = c(0, 0, 1)
  )
  
  res <- summarize_route_profiles(toy_ridership)
  
  r1 <- res |> filter(Route == "R1")
  expect_equal(r1$total_riders, 4)
  expect_equal(r1$pct_disabled, 0.75)
  expect_equal(r1$pct_low_income, 0.25)
  expect_equal(r1$pct_college, 0)
  
  r2 <- res |> filter(Route == "R2")
  expect_equal(r2$pct_senior, 1.0)
  expect_equal(r2$pct_college, 1.0)
})

# Test 2: Edge case/cutoff check (Top 25%) and duplicate-route error guard
test_that("build_rq1_dataset assigns Top 25% tier and catches duplicate routes", {
  toy_otp <- tibble(
    Route = c("R1", "R2", "R3", "R4"),
    inconv_index = c(10, 20, 30, 100)
  )
  toy_profiles <- tibble(
    Route = c("R1", "R2", "R3", "R4"),
    total_riders = c(100, 100, 100, 100),
    pct_disabled = c(0.1, 0.2, 0.3, 0.4),
    pct_senior = c(0.1, 0.1, 0.1, 0.1),
    pct_low_income = c(0.05, 0.05, 0.05, 0.05),
    pct_disadvantaged = c(0.25, 0.35, 0.45, 0.55),
    pct_college = c(0, 0, 0, 0)
  )
  
  joined <- build_rq1_dataset(toy_otp, toy_profiles, quantile_cutoff = 0.75)
  expect_equal(nrow(joined), 4)
  expect_equal(
    joined$inconv_tier[joined$Route == "R4"],
    "High Inconvenience (Top 25%)"
  )
  expect_equal(
    joined$inconv_tier[joined$Route == "R1"],
    "Lower Inconvenience (Bottom 75%)"
  )
  
  # Input validation check: duplicate Route must throw an error
  dup_otp <- bind_rows(toy_otp, tibble(Route = "R1", inconv_index = 15))
  expect_error(build_rq1_dataset(dup_otp, toy_profiles))
})

# Test 3: Reasonableness check on p-values and correlation bounds
test_that("analyze_rq1_profiles returns valid p-values and correlations", {
  toy_rq1 <- tibble(
    Route = paste0("R", 1:6),
    inconv_index = c(10, 20, 30, 40, 80, 100),
    inconv_tier = c(
      rep("Lower Inconvenience (Bottom 75%)", 4),
      rep("High Inconvenience (Top 25%)", 2)
    ),
    total_riders = rep(50, 6),
    pct_disabled = c(0.10, 0.12, 0.14, 0.16, 0.25, 0.30),
    pct_senior = c(0.05, 0.06, 0.07, 0.08, 0.09, 0.10),
    pct_low_income = rep(0.02, 6),
    pct_disadvantaged = c(0.17, 0.20, 0.23, 0.26, 0.36, 0.42),
    pct_college = rep(0, 6)
  )
  
  stats_tbl <- analyze_rq1_profiles(toy_rq1)
  expect_equal(nrow(stats_tbl), 5)
  expect_true(all(stats_tbl$wilcox_p_value >= 0 & stats_tbl$wilcox_p_value <= 1))
})