# DS 330 Final Project - NYC Motor Vehicle Collisions
# Data preprocessing for Leaflet spatial heatmap

library(tidyverse)
library(lubridate)
library(sf)

# Loading required columns
collisions <- read_csv(
  "nyc_collisions.csv",
  col_select = c(
    "CRASH DATE",
    "CRASH TIME",
    "BOROUGH",
    "LATITUDE",
    "LONGITUDE",
    "NUMBER OF PERSONS INJURED",
    "NUMBER OF PERSONS KILLED",
    "COLLISION_ID"
  ),
  show_col_types = FALSE
)

# View original data
print(dim(collisions))
print(glimpse(collisions))
print(colSums(is.na(collisions)))

original_count <- nrow(collisions)

# Rename columns
collisions <- collisions %>%
  rename(
    crash_date = `CRASH DATE`,
    crash_time = `CRASH TIME`,
    borough = BOROUGH,
    latitude = LATITUDE,
    longitude = LONGITUDE,
    injured = `NUMBER OF PERSONS INJURED`,
    killed = `NUMBER OF PERSONS KILLED`,
    collision_id = COLLISION_ID
  )

# Date and time conversion
collisions <- collisions %>%
  mutate(
    crash_date = mdy(crash_date),
    year = year(crash_date),
    weekday = wday(
      crash_date,
      label = TRUE,
      abbr = FALSE,
      week_start = 1
    ),
    hour = as.integer(as.numeric(crash_time) / 3600)
  )

# Missing and invalid temporal data
collisions <- collisions %>%
  filter(
    !is.na(crash_date),
    !is.na(hour),
    hour >= 0,
    hour <= 23
  ) %>%
  mutate(
    borough = replace_na(borough, "UNKNOWN")
  )

temporal_count <- nrow(collisions)

# Missing and invalid geographic data
collisions <- collisions %>%
  filter(
    !is.na(latitude),
    !is.na(longitude),
    latitude >= 40.45,
    latitude <= 40.95,
    longitude >= -74.30,
    longitude <= -73.65
  )

geographic_count <- nrow(collisions)

# Collision severity
collisions <- collisions %>%
  mutate(
    severity = case_when(
      killed > 0 ~ "Fatal",
      killed == 0 & injured > 0 ~ "Injury",
      killed == 0 & injured == 0 ~ "No Injury",
      TRUE ~ "Unknown"
    )
  )

# Loading borough boundaries
borough_boundaries <- st_read(
  "Borough_Boundaries_(water_areas_included)_20261206.geojson",
  quiet = TRUE
)

# Standardize borough names
borough_boundaries <- borough_boundaries %>%
  mutate(boroname = toupper(boroname))

# Convert boundaries to projected coordinates
borough_boundaries <- borough_boundaries %>%
  st_transform(2263) %>%
  st_make_valid()

# Identify collisions with unknown boroughs
unknown_rows <- which(collisions$borough == "UNKNOWN")
unknown_count <- length(unknown_rows)

# Convert unknown collision locations to spatial points
unknown_points <- collisions[unknown_rows, ] %>%
  st_as_sf(
    coords = c("longitude", "latitude"),
    crs = 4326
  ) %>%
  st_transform(2263)

# Match collision points to borough boundaries
matches <- st_intersects(unknown_points, borough_boundaries)

# Identify collisions matching exactly one borough
single_match <- lengths(matches) == 1

matched_boroughs <- vapply(
  matches[single_match],
  function(x) x[1],
  integer(1)
)

# Assign borough names
collisions$borough[unknown_rows[single_match]] <-
  borough_boundaries$boroname[matched_boroughs]

# View borough assignment results
remaining_unknown <- sum(collisions$borough == "UNKNOWN")

print(paste("Originally unknown boroughs:", unknown_count))
print(paste("Successfully assigned:", sum(single_match)))
print(paste("No matching borough:", sum(lengths(matches) == 0)))
print(paste("Ambiguous matches:", sum(lengths(matches) > 1)))
print(paste("Remaining unknown boroughs:", remaining_unknown))

print(paste(
  "Percentage of unknown boroughs resolved:",
  round(100 * sum(single_match) / unknown_count, 2)
))

print(table(collisions$borough))

# View cleaned data
print(dim(collisions))
print(table(collisions$year))
print(table(collisions$borough))
print(table(collisions$severity))
print(summary(collisions$latitude))
print(summary(collisions$longitude))

# Check for duplicate collision IDs
print(paste(
  "Duplicate collision IDs:",
  sum(duplicated(collisions$collision_id))
))

# Select variables for Leaflet
spatial_data <- collisions %>%
  select(
    latitude,
    longitude,
    year,
    weekday,
    hour,
    borough,
    severity,
    injured,
    killed
  )

# Export processed data
write_csv(
  spatial_data,
  "collision_spatial.csv"
)

# View results
print(head(spatial_data))
print(dim(spatial_data))
print(colSums(is.na(spatial_data)))

# Summarize preprocessing results
print(paste("Original collisions:", original_count))

print(paste(
  "Collisions removed due to invalid dates or times:",
  original_count - temporal_count
))

print(paste(
  "Collisions removed due to missing or invalid coordinates:",
  temporal_count - geographic_count
))

print(paste("Total cleaned collisions:", nrow(spatial_data)))

print(paste(
  "Percentage of collisions retained:",
  round(100 * nrow(spatial_data) / original_count, 2)
))

print(paste(
  "Output file size (MB):",
  round(file.size("collision_spatial.csv") / 1e6, 2)
))