# Research Question 3: What connection exists between time inconvenience
# and the 2025 RIPTA service cuts?

library(tidyverse)

#' Create lookup table of September 27, 2025 RIPTA service cuts
#' Source: Save RIPTA Service Cuts Impact Report (Jan 2026)
#' Input: none
#' Output: data frame with Route and cut_type
get_ripta_2025_cuts <- function() {
  full_elim <- c("9X", "12X", "59X", "65X", "73", "80", "88", "89", "231", "301")
  major_cut <- c("3", "4", "6", "13", "14", "16", "18", "23", "28", "29",
                 "35", "55", "58", "63", "64", "68", "69", "71", "75", "76", "95X")
  freq_cut  <- c("1", "17", "19", "20", "21", "22", "27", "30", "31", "32",
                 "33", "34", "50", "51", "54", "56", "57", "60", "61X", "66",
                 "72", "78", "87", "92", "R", "R-LINE")
  
  cuts_df <- bind_rows(
    tibble(Route = full_elim, cut_type = "Full Elimination"),
    tibble(Route = major_cut, cut_type = "Weekend/Segment Cut"),
    tibble(Route = freq_cut,  cut_type = "Frequency/Span Cut")
  )
  
  return(cuts_df)
}

#' Merge route inconvenience metrics and ridership with Sept 2025 service cuts
#' Input: otp_summary_df (data frame), ridership_df (data frame), cuts_df (data frame)
#' Output: merged route-level data frame with cut status and severity rank
build_rq3_dataset <- function(otp_summary_df, ridership_df, cuts_df = get_ripta_2025_cuts()) {
  route_ridership <- ridership_df %>%
    mutate(Route_clean = str_remove(str_trim(toupper(as.character(Route))), "^0+")) %>%
    group_by(Route_clean) %>%
    summarise(total_riders = sum(Ride_Count, na.rm = TRUE), .groups = "drop")
  
  otp_clean <- otp_summary_df %>%
    mutate(Route_clean = str_remove(str_trim(toupper(as.character(Route))), "^0+"))
  
  cuts_clean <- cuts_df %>%
    mutate(Route_clean = str_remove(str_trim(toupper(as.character(Route))), "^0+")) %>%
    distinct(Route_clean, .keep_all = TRUE)
  
  merged <- otp_clean %>%
    left_join(route_ridership, by = "Route_clean") %>%
    left_join(cuts_clean %>% select(Route_clean, cut_type), by = "Route_clean") %>%
    mutate(
      cut_type = if_else(is.na(cut_type), "No Cut", cut_type),
      was_cut  = if_else(cut_type == "No Cut", "No Cut", "Cut (Sept 2025)"),
      cut_rank = case_when(
        cut_type == "No Cut" ~ 0,
        cut_type == "Frequency/Span Cut" ~ 1,
        cut_type == "Weekend/Segment Cut" ~ 2,
        cut_type == "Full Elimination" ~ 3
      )
    )
  
  stopifnot(nrow(merged) == n_distinct(merged$Route_clean))
  stopifnot(sum(merged$was_cut == "Cut (Sept 2025)") > 0)
  return(merged)
}

#' Test whether route inconvenience differs by 2025 service cut status and severity
#' Input: rq3_df (data frame returned by build_rq3_dataset)
#' Output: summary data frame with medians, Wilcoxon p-value, Kruskal p-value, and Spearman rho
analyze_rq3_cuts <- function(rq3_df) {
  w_test <- wilcox.test(inconv_index ~ was_cut, data = rq3_df)
  k_test <- kruskal.test(inconv_index ~ cut_type, data = rq3_df)
  
  if (sd(rq3_df$cut_rank, na.rm = TRUE) > 0 && sd(rq3_df$inconv_index, na.rm = TRUE) > 0) {
    c_test  <- cor.test(rq3_df$cut_rank, rq3_df$inconv_index, method = "spearman", exact = FALSE)
    rho_val <- unname(c_test$estimate)
    rho_p   <- c_test$p.value
  } else {
    rho_val <- NA_real_
    rho_p   <- NA_real_
  }
  
  results <- tibble(
    n_cut_routes        = sum(rq3_df$was_cut == "Cut (Sept 2025)"),
    n_uncut_routes      = sum(rq3_df$was_cut == "No Cut"),
    median_inconv_cut   = median(rq3_df$inconv_index[rq3_df$was_cut == "Cut (Sept 2025)"], na.rm = TRUE),
    median_inconv_uncut = median(rq3_df$inconv_index[rq3_df$was_cut == "No Cut"], na.rm = TRUE),
    wilcox_p_value      = w_test$p.value,
    kruskal_p_value     = k_test$p.value,
    spearman_rho        = rho_val,
    spearman_p_value    = rho_p
  )
  
  return(results)
}

#' Plot route time-inconvenience index across Sept 2025 service cut categories
#' Input: rq3_df (data frame returned by build_rq3_dataset)
#' Output: ggplot boxplot with jittered route observations
plot_rq3_cuts <- function(rq3_df) {
  rq3_df <- rq3_df %>%
    mutate(
      cut_type = factor(
        cut_type,
        levels = c("No Cut", "Frequency/Span Cut", "Weekend/Segment Cut", "Full Elimination")
      )
    )
  
  p <- ggplot(rq3_df, aes(x = cut_type, y = inconv_index, fill = was_cut)) +
    geom_boxplot(alpha = 0.7, outlier.shape = NA) +
    geom_jitter(width = 0.15, alpha = 0.7, size = 2) +
    scale_fill_manual(
      values = c(
        "Cut (Sept 2025)" = "red2",
        "No Cut"          = "forestgreen"
      )
    ) +
    labs(
      title = "Route Time-Inconvenience Index by Sept 2025 Service Cut Severity",
      x = "2025 Service Cut Category",
      y = "Route Inconvenience Index (i_r = p * d_0)",
      fill = "Status"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 15, hjust = 1), legend.position = "none")
  
  return(p)
}