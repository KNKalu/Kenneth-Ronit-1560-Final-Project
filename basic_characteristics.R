#* Cleans the dataset & establishes consistent characteristics for categorical
#* variables that meet the definitions put forward in the project proposal

# move this to IMPORTS and replace w/source() from there 
library(tidyverse)

# using the january-only versions until we come up with a better solution within the repo
january_ridership_cut <- read.csv("C:/Users/kaluk/Documents/PHP1560 Projects/final_project_basefiles/ridership_simulated_january.csv")
january_otp_cut <- read.csv("C:/Users/kaluk/Documents/PHP1560 Projects/final_project_basefiles/otp_simulated_january.csv")


# swapping dots for underscores for clearer naming
names(january_ridership_cut) <- gsub("\\.", "_", names(january_ridership_cut))
names(january_otp_cut) <- gsub("\\.", "_", names(january_otp_cut))



# making the disadvantage characteristic for riders/transformation

ridership_transformed <- january_ridership_cut |> 
  mutate(
    disadvantaged_status = case_when(
      Low_Income == 1 ~ "Yes",
      Type == "Senior" ~ "Yes",
      Type == "Disabled" ~ "Yes",
      .default = "No"
      
    )
  )

# make inconvenience index (categorical)

otp_transformed <- january_otp_cut |> 
  mutate(
    inconv_categorical = case_when(
      Delay.Sec >= 300 ~ "inconvenient",
      Delay.Sec <= -300 ~ "inconvenient",
      .default = "convenient"
      
    )
  )

# make inconvenience index (continuous)

otp_transformed_summary <- otp_transformed |> 
  group_by(Route) |> 
  mutate(mean_delay = mean(Delay.Sec)) |> 
  ungroup() |> 
  group_by(Route, inconv_categorical) |> 
  summarise(
    count = n(),
    mean_delay = mean_delay
  ) |> 
  ungroup() |> 
  group_by(Route) |> 
  summarise(
    count = count,
    route_count = n(),
    mean_delay = mean_delay,
    count_pct = count / route_count
  ) |> 
  summarise(
    inconv_index = abs(mean_delay) * count_pct
    
  )

  
view(otp_transformed_summary)


view(head(ridership_transformed, n = 200L))
view(head(ridership_transformed, n = 200L))