#* Are the most disadvantaged riders 
#* (via rider type, income, and non-collegiate status) 
#* more likely to experience time-inconvenient journeys?
#* Basically figuring out how 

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

college_trip <- ridership_transformed |> 
  filter(College != "None") |> 
  group_by(Date) |> 
  summarize(
    college_type = unique(College)
  )

view(college_trip)

generate_trip_profiles <- function(otp_df, ridership_df){
  
}



# join the trip profiles for each element
# join should only keep trips with delay lengths and ridership data

trip_otp_joined_data <- inner_join(per_trip_ridership, per_trip_otp, by = c("Route", "Date", "Trip"))
                                   
view(trip_otp_joined_data)
