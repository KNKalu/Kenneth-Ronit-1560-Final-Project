#* Are the most disadvantaged riders 
#* (via rider type, income, and non-collegiate status) 
#* more likely to experience time-inconvenient journeys?
#* Basically figuring out how strongly these factors predict having a time-inconvenient journey

# load cleaned data frames from the original sheet
source("basic_characteristics.R")
source("rq1_analysis.R")

# small head data to make this work

ridership_head <- head(ridership_transformed, n = 200L)
otp_head <- head(otp_transformed, n = 200L)



view(ridership_head)
view(otp_head)

# date-route-trip key join
# we have date, trip, and run ID, basically try to reconstruct per-trip inconv index
# per-stop inconv index would basically require us to match delays per stop, and then
# separate those stops by trip because different trips 

#* we need one row per trip in the otp dataset with
#* 1. per-trip inconvenience index
#* 2. trip
#* 3. run id
#* 4. date

per_trip_otp <- otp_transformed |> 
  select(Date, Route, Trip, RunId, Delay_Sec, inconv_categorical) |> 
  group_by(Date, Route, Trip) |> 
  summarise(
    total_stops = n(),
    inconv_count = sum(inconv_categorical == "inconvenient", na.rm = TRUE),
    inconv_pct = inconv_count / total_stops,
    inconv_cat_50 = case_when(
      inconv_pct >= 0.5 ~ "inconvenient",
      .default = "convenient"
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
  

view(per_trip_otp)


#* one row per trip in the ridership dataset with
#* 1. total percentage of people w/disadvantage characteristics
#* 2. collegiate status
#* 3. college identity
#* 4. trip
#* 5. run id
#* 6. date
#* 7. time
#* 


per_trip_ridership <- ridership_transformed  |> 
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

view(per_trip_ridership)



# join the trip profiles for each element
# join should only keep trips with delay lengths and ridership data

trip_otp_joined_data <- inner_join(per_trip_ridership, per_trip_otp, by = c("Route", "Date", "Trip")) 
                                   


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
  select(inconv_index, all_of(predictor_names)) |>  
  mutate(across(all_of(predictor_names), as.numeric)) |>   
  filter(!is.na(inconv_index),
         if_all(all_of(predictor_names), ~ is.finite(.x)))


model_data <- bind_cols(model_data,  as.data.frame(fit_fa$scores) |>    
                          setNames(paste0("Factor", seq_len(ncol(fit_fa$scores)))))


late_model <- glm(
  late ~ inconv_index,
  data = model_data,
  family = binomial()
)

summary(late_model)

# Odds ratio and 95% confidence interval
exp(cbind(OR = coef(late_model), confint(late_model)))
