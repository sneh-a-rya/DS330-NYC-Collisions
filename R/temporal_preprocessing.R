# DS 330 Final Project - NYC Motor Vehicle Collisions
# Data preprocessing for Tableau temporal heatmap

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

# Missing and invalid data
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

# Count collisions with unknown boroughs
unknown_count <- sum(collisions$borough == "UNKNOWN")

# Identify unknown boroughs with valid geographic coordinates
unknown_rows <- which(
  collisions$borough == "UNKNOWN" &
    !is.na(collisions$latitude) &
    !is.na(collisions$longitude) &
    collisions$latitude >= 40.45 &
    collisions$latitude <= 40.95 &
    collisions$longitude >= -74.30 &
    collisions$longitude <= -73.65
)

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

print(paste(
  "Unknown boroughs with valid coordinates:",
  length(unknown_rows)
))

print(paste(
  "Unknown boroughs without valid coordinates:",
  unknown_count - length(unknown_rows)
))

print(paste("Successfully assigned:", sum(single_match)))
print(paste("No matching borough:", sum(lengths(matches) == 0)))
print(paste("Ambiguous matches:", sum(lengths(matches) > 1)))
print(paste("Remaining unknown boroughs:", remaining_unknown))

print(paste(
  "Percentage of unknown boroughs resolved:",
  round(100 * sum(single_match) / unknown_count, 2)
))

# View cleaned data
print(dim(collisions))
print(table(collisions$year))
print(table(collisions$borough))
print(table(collisions$severity))

# Combine collision counts for Tableau
heatmap_data <- collisions %>%
  group_by(year, borough, weekday, hour, severity) %>%
  summarise(
    collision_count = n(),
    .groups = "drop"
  ) %>%
  arrange(year, borough, weekday, hour, severity)

# Create output directory if needed
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

# Export processed data
write_csv(
  heatmap_data,
  "data/processed/collision_heatmap.csv"
)

# View results
print(head(heatmap_data))
print(dim(heatmap_data))
print(paste("Total cleaned collisions:", nrow(collisions)))
print(paste("Total aggregated collisions:",
            sum(heatmap_data$collision_count)))