library(testthat)
library(dplyr)

# Load RQ3 functions regardless of working directory
if (file.exists("../rq3_analysis.R")) {
  source("../rq3_analysis.R")
} else {
  source("rq3_analysis.R")
}

# Test 1: Known-answer check on cut classification, leading zeros, and ridership sums
test_that("build_rq3_dataset classifies cut tiers and sums ridership correctly", {
  toy_otp <- tibble(
    Route        = c("01", "80", "24L"),
    inconv_index = c(150, 200, 300)
  )
  
  toy_ridership <- tibble(
    Route      = c("1", "1", "80", "24L"),
    Ride_Count = c(40, 60, 25, 10)
  )
  
  res <- build_rq3_dataset(toy_otp, toy_ridership)
  
  expect_equal(nrow(res), 3)
  expect_equal(res$total_riders[res$Route_clean == "1"], 100)
  expect_equal(res$cut_type[res$Route_clean == "1"], "Frequency/Span Cut")
  expect_equal(res$was_cut[res$Route_clean == "1"], "Cut (Sept 2025)")
  expect_equal(res$cut_rank[res$Route_clean == "80"], 3)
  expect_equal(res$cut_type[res$Route_clean == "24L"], "No Cut")
  expect_equal(res$was_cut[res$Route_clean == "24L"], "No Cut")
})

# Test 2: Edge case and input validation checks (duplicate routes & unmatched routes)
test_that("build_rq3_dataset errors on duplicate routes or zero cut matches", {
  toy_ridership <- tibble(Route = c("1", "24L"), Ride_Count = c(50, 20))
  
  dup_otp <- tibble(
    Route        = c("1", "01"),
    inconv_index = c(100, 120)
  )
  expect_error(build_rq3_dataset(dup_otp, toy_ridership))
  
  unmatched_otp <- tibble(
    Route        = c("999"),
    inconv_index = c(50)
  )
  expect_error(build_rq3_dataset(unmatched_otp, toy_ridership))
})

# Test 3: Statistical output accuracy and bounds check
test_that("analyze_rq3_cuts computes exact medians and valid p-values", {
  toy_rq3 <- tibble(
    Route_clean  = c("1", "80", "24L", "40"),
    inconv_index = c(100, 200, 250, 350),
    was_cut      = c("Cut (Sept 2025)", "Cut (Sept 2025)", "No Cut", "No Cut"),
    cut_type     = c("Frequency/Span Cut", "Full Elimination", "No Cut", "No Cut"),
    cut_rank     = c(1, 3, 0, 0)
  )
  
  stats_tbl <- analyze_rq3_cuts(toy_rq3)
  
  expect_equal(nrow(stats_tbl), 1)
  expect_equal(stats_tbl$n_cut_routes, 2)
  expect_equal(stats_tbl$n_uncut_routes, 2)
  expect_equal(stats_tbl$median_inconv_cut, 150)
  expect_equal(stats_tbl$median_inconv_uncut, 300)
  expect_true(stats_tbl$wilcox_p_value >= 0 && stats_tbl$wilcox_p_value <= 1)
  expect_true(stats_tbl$kruskal_p_value >= 0 && stats_tbl$kruskal_p_value <= 1)
  expect_true(stats_tbl$spearman_rho >= -1 && stats_tbl$spearman_rho <= 1)
})