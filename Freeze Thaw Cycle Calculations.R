### This script creates data frames for multiple calculations#####
    #Daily
      #did a FT cycle happen?
      #magnitude of temp difference
    #Monthly
      #Number of FT cycles per month/per year
      #magnitude of temp difference
    #Year
      #number of FT cycles  
#Download needed packages
install.packages("tidyr")
install.packages("dplyr")
install.packages("arrow")
install.packages("lubridate")

#Load needed packages
library(tidyr)
library(dplyr)#add columns and do calculations
library(arrow)#work with parquet file
library(lubridate)

#Loading in FT Cycle data frame (No calculations)
dataframe <- read_parquet("~/Plant research/R/UP_Climate_AllYears.parquet")

Sys.setlocale("LC_TIME", "English") #all text produced is in English
############################################Calculations and adding columns##########################################################


#Making required columns for calculations
dataframe_modified<- dataframe %>%
  mutate(FT_yes_or_no = ifelse(min_temp <0 & max_temp >0, 1,0)) %>% #creates binary column that says whether a FT cycle happened (1=yes 0=no)
  group_by(lat,long)%>%                                                    #creates unique ID column for each location
  mutate(location_ID = cur_group_id())%>%
  ungroup() %>% 
  mutate(Date = as.Date(Day_of_Year - 1, origin = paste0(Year, "-01-01")), #create month column
  Month = month(Date, label = TRUE))
  
View(dataframe_modified)
#############Calculation for entire UP#################
#avg number of FT cycles per month by year for entire UP by taking 1'/total rows * num of days in the month
monthly_yearly_FT_summary <- dataframe_modified %>% 
  group_by(Year, Month) %>%
  summarize(
   , # Days per site
    .groups = "drop"
  )

write.csv(monthly_yearly_FT_summary, "~/Plant research/R/calculated_data_frames/monthly_yearly_FT_summary.csv")
View(monthly_yearly_FT_summary)

#total number of FT Cycles per year for entire UP
yearly_FT_summary <- monthly_yearly_FT_summary %>% 
  group_by(Year) %>%
  summarize(
    FT_days_per_year = round(sum(avg_FT_days, na.rm = TRUE),2), #total number of FT cycles 
    .groups = "drop"
  )

write.csv(monthly_yearly_FT_summary, "~/Plant research/R/calculated_data_frames/yearly_FT_summary.csv")
View(yearly_FT_summary)

    ##Visualizing the total number of FT Cycles per year for the entire UP
      library(ggplot2)
        ggplot(yearly_FT_summary, aes(x = Year, y = FT_days_per_year)) +
         geom_line(color = "steelblue", size = 1) +
         geom_point(color = "magenta", size = 2) +
         geom_smooth(method = "lm", color = "darkgreen", se = TRUE, linetype = "solid")
        
        ggplot(yearly_FT_summary, aes(x = Year, y = FT_days_per_year)) +
          geom_col(fill = "steelblue") +
          labs(
            title = "Annual Freeze-Thaw Cycles by Year",
            x = "Year",
            y = "Average FT Days per Year"
          ) +
          theme_minimal()
        
        
#############Calculations by location#################

monthly_FT_by_location <- dataframe_modified %>% #number of FT cycles each month per year, by location_ID
  group_by(location_ID, lat, long, Year, Month) %>%
  summarize(
  num_FT_cycles = sum(FT_yes_or_no, na.rm = TRUE),
  avg_FT_temp_range = round(
    mean((max_temp - min_temp)[FT_yes_or_no == 1], na.rm = TRUE), 
    2
  ),
    .groups = "drop"
  ) %>%
          mutate(avg_FT_temp_range = ifelse(is.nan(avg_FT_temp_range), 0, avg_FT_temp_range)) %>%
          arrange(location_ID, Year, Month)

write.csv(monthly_FT_by_location, "~/Plant research/R/calculated_data_frames/monthly_FT_by_location.csv")       
View(monthly_FT_by_location)


