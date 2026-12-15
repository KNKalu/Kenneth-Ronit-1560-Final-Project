#* Cleans the dataset & establishes consistent characteristics for categorical
#* variables that meet the definitions put forward in the project proposal

library(tidyverse)
library(psych)

# Load January datasets (keep data outside the Git repo)
january_ridership_cut <- read.csv("C:/Users/kaluk/Downloads/ridership_simulated_january.csv")
january_otp_cut <- read.csv("C:/Users/kaluk/Documents/PHP1560 Projects/final_project_basefiles/otp_simulated_january.csv")


# Swapping dots for underscores for clearer naming, inc. function
clean_columns <- function(colnames){
  colnames_new <- gsub(".", "_", x = colnames, fixed = TRUE)
  return(colnames_new)
}

names(january_ridership_cut) <- clean_columns(names(january_ridership_cut))
names(january_otp_cut) <- clean_columns(names(january_otp_cut))


# 1. Establish disadvantaged status on ridership data
ridership_transformed <- january_ridership_cut |> 
  mutate(
    disadvantaged_status = case_when(
      Low_Income == 1 ~ "Yes",
      Type == "Senior" ~ "Yes",
      Type == "Disabled" ~ "Yes",
      .default = "No"
    )
  )

# 2. Flag time-inconvenient stops (>5 min late OR >5 min early)
otp_transformed <- january_otp_cut |> 
  mutate(
    inconv_categorical = case_when(
      Delay_Sec >= 300 ~ "inconvenient",
      Delay_Sec <= -300 ~ "inconvenient",
      .default = "convenient"
    )
  )

# 3. Compute continuous route-level inconvenience index (i_r = p * d_0)
otp_transformed_summary <- otp_transformed |> 
  group_by(Route) |> 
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
