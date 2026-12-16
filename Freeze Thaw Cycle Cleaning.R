
### This script cleans the nc files by year#######
library(terra)
library(dplyr)
library(tidyr)
library(lubridate)
library(tigris) # Added to fetch the exact UP spatial polygon
options(tigris_use_cache = TRUE)

##### Creating csv #####
# 1. Path to the data file
nc_files <- list.files(
  path = "~/Plant research/Testing data/NOAA/all/2026",
  pattern = "\\.nc$",
  full.names = TRUE,
  recursive = TRUE
)

# 2. Retrieve exact UP polygon boundary
# Download Michigan counties and filter for the 15 UP counties
up_counties <- c(
  "Alger", "Baraga", "Chippewa", "Delta", "Dickinson", 
  "Gogebic", "Houghton", "Iron", "Keweenaw", "Luce", 
  "Mackinac", "Marquette", "Menominee", "Ontonagon", "Schoolcraft"
)

up_sf <- counties(state = "MI", cb = TRUE) %>%
  filter(NAME %in% up_counties)

# Convert sf object to terra SpatVector
up_vector <- vect(up_sf)

# 3. Load, crop to bounding box, and mask to EXACT UP boundary
# Load raster data
r_min_raw <- rast(nc_files, subds = "tmin")
r_max_raw <- rast(nc_files, subds = "tmax")

# Ensure vector CRS matches raster CRS
up_vector <- project(up_vector, crs(r_min_raw))

# Crop first to speed up processing, then mask out points outside the UP border
r_min <- mask(crop(r_min_raw, up_vector), up_vector)
r_max <- mask(crop(r_max_raw, up_vector), up_vector)

# 4. Extract dates from raster timestamps
dates <- as.Date(time(r_min))

# 5. Extract values as data frames (na.rm = TRUE drops points outside the UP mask)
df_min <- as.data.frame(r_min, xy = TRUE, na.rm = TRUE)
df_max <- as.data.frame(r_max, xy = TRUE, na.rm = TRUE)

# 6. Rename value columns to matching date strings
colnames(df_min)[-c(1, 2)] <- as.character(dates)
colnames(df_max)[-c(1, 2)] <- as.character(dates)

# 7. Pivot both to long format data frame
df_min_long <- df_min %>%
  pivot_longer(cols = -c(x, y), names_to = "date_str", values_to = "min_temp")

df_max_long <- df_max %>%
  pivot_longer(cols = -c(x, y), names_to = "date_str", values_to = "max_temp")

# 8. Join by coordinate AND date string
final_table <- df_min_long %>%
  left_join(df_max_long, by = c("x", "y", "date_str")) %>%
  mutate(
    date = as.Date(date_str),
    Year = year(date),
    Day_of_Year = yday(date)
  ) %>%
  rename(long = x, lat = y) %>%
  select(lat, long, min_temp, max_temp, Day_of_Year, Year)

#9. Reduce the number of sig figs to save space
final_table_compact <- final_table %>%
  mutate(
    lat = round(lat, 5),
    long = round(long, 5),
    min_temp = round(min_temp, 2),
    max_temp = round(max_temp, 2)
  )

# 10. Save to designated compacted data folder
write.csv(final_table_compact, "~/Plant research/Compact csv files/compact2025.csv", row.names = FALSE)
# Inspect result
head(final_table)

###########################Combining files ###############################
# This script combine all of the csv files into one csv, then compresses them into both a zipped csv, and a parquet file

library(dplyr)
library(vroom)      # Fast multi-file reader
# OR: library(data.table)

# 1. Get list of all yearly CSV files
csv_folder <- "~/Plant research/Compact csv files/"  
file_paths <- list.files(
  path = csv_folder, 
  pattern = "^compact(19[5-9][0-9]|20[0-2][0-9])\\.csv$", # Matches 1951-2025 CSV files
  full.names = TRUE
)

# 2. Read and stack all files into one table
all_years_df <- vroom(file_paths, show_col_types = FALSE)

# 3. Verify total rows and year range
summary(all_years_df$Year)
head(all_years_df)

# 4. Save combined output as a compressed parquet 
library(arrow)
write_parquet(all_years_df, "~/Plant research/R/UP_Climate_AllYears.parquet")

# Or save as a single compressed CSV if needed (alternative that I created just in case)
write.csv(all_years_df, gzfile("~/Plant research/R/UP_Climate_AllYears.csv.gz"), row.names = FALSE)

#view parquet file
install.packages("arrow")
library(arrow)

# Read the parquet file into an R data frame
df <- read_parquet("~/Plant research/R/UP_Climate_AllYears.parquet")

# View in RStudio viewer window
View(df)

# Or inspect the structure and first few rows in console (avoids loading the entire data set)
head(df)
