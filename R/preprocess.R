# DS 330 Final Project - NYC Motor Vehicle Collisions
# Data preprocessing for Tableau temporal heatmap

library(tidyverse)
library(lubridate)

# Loading required columns
collisions <- read_csv(
    "data/raw/Motor_Vehicle_Collisions.csv",
    col_select = c(
        "CRASH DATE",
        "CRASH TIME",
        "BOROUGH",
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