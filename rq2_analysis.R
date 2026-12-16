#* Are the most disadvantaged riders 
#* (via rider type, income, and non-collegiate status) 
#* more likely to experience time-inconvenient journeys?
#* Use logistic and linear regression to determine predictive factors for respectively, 
#* the possibility that more than 50% of stops on a trip are inconvenient (logistic regression)
#* the association between numerical inconvenience (via inconvenience index scores)
#* and predictors of inconvenience 

# load cleaned data frames from the original sheet
source("basic_characteristics.R")
source("rq1_analysis.R")


#' use the date-route-trip key join to create per-trip inconvenience index using
#' both the ridership and otp dataset
#' reconstruct per-trip inconvenience index using date, trip, and run ID
#' @param otp_summary_dataset one row per stop dataset of RIPTA trips with necessary columns
#' Date, Route, Trip, and inconv_categorical
#' this dataset is transformed from the original per-stop dataset (otp_transformed) in basic_characteristics.R
#' @param ridership_dataset one row per rider dataset of individual RIPTA riders with necessary columns
#' Ride_ID, Date, Time, Route, Trip, Type, Low_Income, College, RunId, Ride_Count, disadvantaged_status
#' dataset is transformed from original per-rider dataset (ridership_transformed) in basic_characteristics.R 
#' @return joined one-row-per-trip dataset consisting of route, trip, date, total number of riders,
#'  


build_rq2_dataset <- function(otp_summary_dataset, ridership_dataset){
  needed_otp <- c("Date", "Route", "Trip", "inconv_categorical")
  if (!is.data.frame(otp_summary_dataset) || !all(needed_otp %in% names(otp_summary_dataset))) {
    stop("`otp_summary_dataset` must have columns: Date, Route, Trip, and inconv_categorical.")
  }
  
  needed_ridership <- c("Ride_ID", 
                        "Date", 
                        "Time", 
                        "Route", 
                        "Trip", 
                        "Type",
                        "Low_Income", 
                        "College",
                        "RunId", 
                        "Ride_Count", 
                        "disadvantaged_status"
                        )
  
  
  if (!is.data.frame(ridership_dataset) || !all(needed_ridership %in% names(ridership_dataset))) {
    stop("`ridership_dataset` must have columns: Ride_ID, Date, Time, Route, Trip, Type, Low_Income, College, RunId, Ride_Count, disadvantaged_status.")
  }
  
  #* adding variables pertaining to inconvenience:
  #* inconv_count: number of inconvenient stops in each trip (where inconvenience is a delay >300 sec or
  #* early arrival >300 sec)
  #* inconv_pct: percentage of inconvenient stops in a trip's total stops
  #* inconv_cat_50: binary variable where 0 represents a trip where 50% or more stops are inconvenient
  #* inconvenience index: defined in rq1_analysis.R
  per_trip_otp <- otp_summary_dataset |> 
    select(Date, Route, Trip, RunId, Delay_Sec, inconv_categorical) |> 
    group_by(Date, Route, Trip) |> 
    summarise(
      total_stops = n(),
      inconv_count = sum(inconv_categorical == "inconvenient", na.rm = TRUE),
      inconv_pct = inconv_count / total_stops,
      inconv_cat_50 = case_when(
        inconv_pct >= 0.5 ~ 0,
        .default = 1
      ),
      p = inconv_count / total_stops,
      d_0 = ifelse(
        inconv_count > 0,
        mean(abs(Delay_Sec[inconv_categorical == "inconvenient"]), na.rm = TRUE),
        0
      ),
      inconv_index = p * d_0,
      .groups = "drop"
    )
  
  
  # adding variables pertaining to rider disadvantage
  per_trip_ridership <- ridership_dataset  |> 
    select(Ride_ID,
           Date, 
           Time, 
           Route, 
           Trip, 
           Type, 
           Low_Income, 
           College, 
           RunId, 
           Direction, 
           Ride_Count, 
           disadvantaged_status) |> 
    group_by(Route, Trip, Date) |> 
    summarise(
      total_riders      = sum(Ride_Count, na.rm = TRUE),
      pct_disabled      = sum(Ride_Count[Type == "Disabled"], na.rm = TRUE) / total_riders,
      pct_senior        = sum(Ride_Count[Type == "Senior"], na.rm = TRUE) / total_riders,
      pct_low_income    = sum(Ride_Count[Low_Income == 1], na.rm = TRUE) / total_riders,
      pct_disadvantaged = sum(Ride_Count[disadvantaged_status == "Yes"], na.rm = TRUE) / total_riders,
      pct_college       = sum(Ride_Count[College == 1], na.rm = TRUE) / total_riders,
      colleges_represented = paste(unique(College), collapse = ", "),
      .groups = "drop"
    )
  
  # join the trip profiles for each element
  # NB!: join should only keep trips with delay lengths and ridership data
  # any stops or rides without route, date, and trip will be deleted
  
  trip_otp_joined_data <- inner_join(per_trip_ridership, per_trip_otp, by = c("Route", "Date", "Trip"))
  return(trip_otp_joined_data)
}










# assess whether or not disadvantage and delay index correlated on a trip level
# figure out whether or not individual measures of disadvantage were predictors on a trip level
# determine whether or not collegiate status was a predictor of trip level

analyze_rq2_profiles <- function(joined_data){
  
  
  results <- lapply(corr_vars, function(var) {
    corr_vars <- c("pct_disabled", "pct_senior", "pct_low_income", "pct_disadvantaged", "pct_college"),
    trip_c_test <- cor.test(trip_otp_joined_data$inconv_index, trip_otp_joined_data[[var]], method = "spearman", exact = FALSE)
    
    
  })
  
}

#* assessing whether or not the percentage of people on any given trip is a predictor
#* for trip lateness -> both categorical lateness as expressed by inconv_count and 
#* lateness expressed numerically by inconv_index
predictor_names <- c("pct_disabled",
                     "pct_senior",
                     "pct_low_income",
                     "pct_disadvantaged",
                     "pct_college",
                     "total_riders")

predicted_names <- c("inconv_cat_50",
                     "inconv_index")

fa_data <- trip_otp_joined_data |>  
  select(all_of(predictor_names)) |>  
  mutate(across(everything(), as.numeric)) |>  
  filter(if_all(everything(), is.finite)) |>  
  select(where(~ sd(.x) > 0))

cor(fa_data)

# create scree plots to determine how many factors should be used for prediction

psych::fa.parallel(fa_data, fa = "fa", fm = "ml")


# fit a factor analysis model based on the data with two predictors based on the
# scree plot
fit_fa <- psych::fa(fa_data, 
                    nfactors = 2, 
                    rotate = "oblimin", 
                    fm = "ml", 
                    scores = "regression")

print(fit_fa$loadings, cutoff = 0.30)


# data frame with each factor loading 
loadings_df <- as.data.frame(unclass(fit_fa$loadings)) |>
  tibble::rownames_to_column("predictor") |>
  tidyr::pivot_longer(
    cols = -predictor,
    names_to = "factor",
    values_to = "loading"
  )

ggplot(loadings_df, aes(x = factor, y = predictor, fill = loading)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", loading)), size = 3) +
  scale_fill_gradient2(
    low = "blue", mid = "white", high = "red",
    midpoint = 0, limits = c(-1, 1)
  ) +
  labs(x = NULL, y = NULL, fill = "Loading") +
  theme_minimal()

model_data <- trip_otp_joined_data |>  
  select(all_of(c(predictor_names, predicted_names))) |>  
  mutate(across(all_of(predictor_names), as.numeric)) |>   
  filter(if_all(all_of(predictor_names), ~ is.finite(.x)))


# model_data <- bind_cols(model_data,  as.data.frame(fit_fa$scores) |>    
#                           setNames(paste0("Factor", seq_len(ncol(fit_fa$scores)))))

factor_scores <- as.data.frame(fit_fa$scores)
names(factor_scores) <- paste0("Factor", seq_len(ncol(factor_scores)))
model_data <- bind_cols(model_data, factor_scores)

view(model_data)

inconv_model <- glm(
  inconv_cat_50  ~ Factor1 + Factor2,
  data = model_data,
  family = binomial()
)

summary(inconv_model)

# Odds ratio and 95% confidence interval
exp(cbind(OR = coef(inconv_model), confint(inconv_model)))


model_data$predicted_inconv <- predict(inconv_model, newdata = model_data, type = "response")


view(model_data)


roc_fit <- roc(model_data$inconv_cat_50, predict(inconv_model, type = "response"))
plot(roc_fit,  col = "steelblue",  main = paste("ROC curve; AUC =", round(auc(roc_fit), 3)))








inconv_index_model <- lm(
  inconv_index ~ Factor1 + Factor2,
  data = model_data
)


ggplot(model_data, aes(x = inconv_cat_50, y = predicted_inconv)) +  
  geom_boxplot() +
  theme_minimal()


plot_data <- model_data |>  
  pivot_longer(cols = c(Factor1, Factor2),    
                                         names_to = "factor",
                                         values_to = "score")



model_data$predicted_inconv_index <- predict(inconv_index_model)
ggplot(model_data, aes(x = inconv_index, y = predicted_inconv_index)) +  
  geom_point(alpha = 0.35) +  
  geom_smooth() +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +  
  labs(x = "Predicted inconvenience index value (minutes)",
       y = "Observed lateness (minutes)") +  
  theme_minimal()


model_data$residual <- resid(inconv_index_model)
ggplot(model_data, aes(x = predicted_inconv_index, y = residual)) +  
  geom_point(alpha = 0.35) +  
  geom_hline(yintercept = 0, linetype = "dashed") +  
  geom_smooth(se = FALSE, color = "steelblue") +  
  labs(x = "Predicted inconvenience index value (minutes)",
       y = "Residual (observed - predicted)") +  
  theme_minimal()
  