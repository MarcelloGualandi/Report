# ============================================================
# SUTAI-MYANGAN UGALZAT
# CAMERA TRAP ANALYSIS
# OBJECTIVE 2
# SNOW LEOPARD CAMERA TRAP DATA
# ============================================================

library(tidyverse)
library(lubridate)
library(janitor)

# ============================================================
# 1. IMPORT
# ============================================================

su <- read_csv(
  "record_table_15min_SL_SU-MU.csv"
)

glimpse(su)

names(su)

# ============================================================
# 2. DATA QUALITY CHECK
# ============================================================

# Dataset dimensions

nrow(su)

# Missing values

missing_summary <- su %>%
  summarise(
    across(
      everything(),
      ~sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "Variable",
    values_to = "Missing"
  ) %>%
  arrange(desc(Missing))

missing_summary

# Duplicate rows

nrow(su)

nrow(
  distinct(su)
)

# Species check

table(su$Species)

# Station names

su %>%
  count(
    Station,
    sort = TRUE
  )

# ============================================================
# 3. DATE HANDLING
# ============================================================

su <- su %>%
  mutate(
    DateTimeOriginal =
      mdy_hm(DateTimeOriginal),
    
    Date =
      mdy(Date)
  )

# Date range

range(
  su$Date,
  na.rm = TRUE
)

range(
  su$DateTimeOriginal,
  na.rm = TRUE
)

# Coverage

coverage_tbl <- su %>%
  summarise(
    First_detection =
      min(Date),
    Last_detection =
      max(Date),
    Monitoring_days =
      as.numeric(
        max(Date) -
          min(Date)
      )
  )

coverage_tbl

# ============================================================
# 4. EVENTS
# ============================================================

# 1 row = 1 independent event

events_tbl <- tibble(
  Independent_events =
    nrow(su)
)

events_tbl

# ============================================================
# 5. PHOTOGRAPHS
# ============================================================

photo_tbl <- su %>%
  summarise(
    Total_photos =
      sum(
        n_images,
        na.rm = TRUE
      ),
    
    Mean_photos_per_event =
      mean(
        n_images,
        na.rm = TRUE
      ),
    
    Max_photos_per_event =
      max(
        n_images,
        na.rm = TRUE
      )
  )

photo_tbl

# ============================================================
# 6. CAMERA STATIONS
# ============================================================

station_summary <- su %>%
  summarise(
    Stations_with_detections =
      n_distinct(Station)
  )

station_summary

station_events <- su %>%
  count(
    Station,
    sort = TRUE
  )

station_events

# Plot

ggplot(
  station_events,
  aes(
    x =
      reorder(
        Station,
        n
      ),
    y = n
  )
) +
  geom_col(
    fill = "#4575B4"
  ) +
  coord_flip() +
  geom_text(
    aes(label = n),
    hjust = -0.1
  ) +
  theme_classic() +
  labs(
    title =
      "Independent snow leopard events by station",
    x = NULL,
    y = "Events"
  )

# ============================================================
# 7. MONTHLY DISTRIBUTION
# ============================================================

events_month <- su %>%
  mutate(
    Month =
      floor_date(
        Date,
        "month"
      )
  ) %>%
  count(Month)

events_month

ggplot(
  events_month,
  aes(
    Month,
    n
  )
) +
  geom_col(
    fill = "#1B9E77"
  ) +
  geom_text(
    aes(label = n),
    vjust = -0.3
  ) +
  theme_classic() +
  labs(
    title =
      "Monthly snow leopard detections",
    x = NULL,
    y = "Independent events"
  )

# ============================================================
# 8. HOURLY ACTIVITY
# ============================================================

hourly_tbl <- su %>%
  mutate(
    Hour =
      hour(
        DateTimeOriginal
      )
  ) %>%
  count(Hour)

hourly_tbl

ggplot(
  hourly_tbl,
  aes(
    Hour,
    n
  )
) +
  geom_col(
    fill = "#D73027"
  ) +
  theme_classic() +
  labs(
    title =
      "Hourly distribution of detections",
    x = "Hour",
    y = "Events"
  )

# ============================================================
# 9. DAY VS NIGHT
# ============================================================

su_day_night <- su %>%
  mutate(
    Hour =
      hour(
        DateTimeOriginal
      ),
    
    Period =
      case_when(
        Hour >= 6 &
          Hour < 18 ~ "Day",
        
        TRUE ~ "Night"
      )
  )

daynight_tbl <- su_day_night %>%
  count(Period)

daynight_tbl

ggplot(
  daynight_tbl,
  aes(
    x = Period,
    y = n,
    fill = Period
  )
) +
  geom_col() +
  geom_text(
    aes(label = n),
    vjust = -0.2
  ) +
  theme_classic() +
  theme(
    legend.position = "none"
  ) +
  labs(
    title =
      "Day vs night detections",
    y = "Events"
  )

# ============================================================
# 10. EVENTS VS PHOTOS
# ============================================================

events_vs_photos <- tibble(
  Metric = c(
    "Independent events",
    "Photographs"
  ),
  Value = c(
    nrow(su),
    sum(
      su$n_images,
      na.rm = TRUE
    )
  )
)

events_vs_photos

ggplot(
  events_vs_photos,
  aes(
    x = Metric,
    y = Value,
    fill = Metric
  )
) +
  geom_col() +
  geom_text(
    aes(label = Value),
    vjust = -0.3
  ) +
  theme_classic() +
  theme(
    legend.position = "none"
  )

# ============================================================
# 11. INTERNAL NOTE CHECKS
# ============================================================

# Large image bursts

su %>%
  arrange(
    desc(n_images)
  )

# Events with large photo numbers

su %>%
  filter(
    n_images >= 20
  )

# Delta time check

summary(
  su$delta.time.mins
)

# ============================================================
# 12. DONOR REPORT SUMMARY
# ============================================================

objective2_summary <- tibble(
  Indicator = c(
    "Independent snow leopard events",
    "Stations with detections",
    "First detection",
    "Last detection",
    "Monitoring duration (days)",
    "Total photographs"
  ),
  Value = c(
    nrow(su),
    n_distinct(su$Station),
    min(su$Date),
    max(su$Date),
    as.numeric(
      max(su$Date) -
        min(su$Date)
    ),
    sum(
      su$n_images,
      na.rm = TRUE
    )
  )
)

objective2_summary

# ============================================================
# EXPORT
# ============================================================

write_csv(
  station_events,
  "SU_station_events.csv"
)

write_csv(
  events_month,
  "SU_events_month.csv"
)

write_csv(
  hourly_tbl,
  "SU_hourly_activity.csv"
)

write_csv(
  objective2_summary,
  "SU_objective2_summary.csv"
)
## GRAFICO ACTIVITY PATTERN
activity_data <- su %>%
  mutate(
    time_decimal =
      hour(DateTimeOriginal) +
      minute(DateTimeOriginal)/60
  )

ggplot(
  activity_data,
  aes(x = time_decimal)
) +
  geom_density(
    linewidth = 1.2,
    color = "#D73027",
    fill = "#D73027",
    alpha = 0.2
  ) +
  scale_x_continuous(
    breaks = c(
      0,6,12,18,24
    ),
    labels = c(
      "Midnight",
      "Sunrise",
      "Noon",
      "Sunset",
      "Midnight"
    )
  ) +
  theme_classic() +
  labs(
    title = "Snow leopard activity pattern",
    x = "Time",
    y = "Density"
  )

# ============================================================
# END
# ============================================================
