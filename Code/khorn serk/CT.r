# ============================================================
# KHORK SERK
# CAMERA TRAP ANALYSIS
# OBJECTIVE 2
# SNOW LEOPARD CAMERA TRAP DATA
# ============================================================

library(tidyverse)
library(lubridate)

# ============================================================
# 1. IMPORT
# ============================================================

ks <- read_csv(
  "record_table_15min_SL_KS.csv"
)

glimpse(ks)

# ============================================================
# 2. DATE PARSING
# ============================================================

ks <- ks %>%
  mutate(
    DateTimeOriginal =
      mdy_hm(DateTimeOriginal),
    
    Date =
      mdy(Date)
  )

# ============================================================
# 3. DATA QUALITY CHECK
# ============================================================

nrow(ks)

nrow(
  distinct(ks)
)

missing_summary <- ks %>%
  summarise(
    across(
      everything(),
      ~sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "missing"
  ) %>%
  arrange(desc(missing))

missing_summary

table(ks$Species)

# ============================================================
# 4. COVERAGE
# ============================================================

coverage_tbl <- ks %>%
  summarise(
    First_detection = min(Date),
    Last_detection = max(Date),
    Monitoring_days =
      as.numeric(
        max(Date) -
          min(Date)
      )
  )

coverage_tbl

# ============================================================
# 5. EVENTS / STATIONS / PHOTOS
# ============================================================

events_tbl <- tibble(
  Independent_events = nrow(ks)
)

events_tbl

photo_tbl <- ks %>%
  summarise(
    Total_photos =
      sum(n_images),
    
    Mean_photos =
      mean(n_images),
    
    Max_photos =
      max(n_images)
  )

photo_tbl

station_summary <- ks %>%
  summarise(
    Stations_with_detections =
      n_distinct(Station)
  )

station_summary

# ============================================================
# 6. EVENTS BY STATION
# ============================================================

station_events <- ks %>%
  count(
    Station,
    sort = TRUE
  )

station_events

ggplot(
  station_events,
  aes(
    x = reorder(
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
    title = "Independent snow leopard events by station",
    x = NULL,
    y = "Events"
  )

# ============================================================
# 7. EVENTS BY MONTH
# ============================================================

events_month <- ks %>%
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
    vjust = -0.4
  ) +
  theme_classic() +
  labs(
    title = "Monthly snow leopard detections",
    x = NULL,
    y = "Independent events"
  )

# ============================================================
# 8. HOURLY ACTIVITY
# ============================================================

hourly_tbl <- ks %>%
  mutate(
    Hour =
      hour(DateTimeOriginal)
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
# 9. DAY / NIGHT
# ============================================================

daynight_tbl <- ks %>%
  mutate(
    Hour =
      hour(DateTimeOriginal),
    
    Period =
      case_when(
        Hour >= 6 &
          Hour < 18 ~ "Day",
        TRUE ~ "Night"
      )
  ) %>%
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
    vjust = -0.3
  ) +
  theme_classic() +
  theme(
    legend.position = "none"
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
    nrow(ks),
    sum(ks$n_images)
  )
)

events_vs_photos

ggplot(
  events_vs_photos,
  aes(
    Metric,
    Value,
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
# 11. ACTIVITY PATTERN (KERNEL)
# ============================================================

activity_tbl <- ks %>%
  mutate(
    decimal_time =
      hour(DateTimeOriginal) +
      minute(DateTimeOriginal) / 60
  )

ggplot(
  activity_tbl,
  aes(
    x = decimal_time
  )
) +
  geom_density(
    color = "#D73027",
    linewidth = 1.2,
    fill = "#D73027",
    alpha = 0.15
  ) +
  scale_x_continuous(
    breaks = c(
      0, 6, 12, 18, 24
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
    title =
      "Snow leopard activity pattern",
    x = "Time",
    y = "Density"
  )

# ============================================================
# 12. DONOR REPORT TABLE
# ============================================================

objective2_summary <- tibble(
  Indicator = c(
    "Independent events",
    "Stations with detections",
    "First detection",
    "Last detection",
    "Monitoring duration (days)",
    "Total photographs"
  ),
  Value = c(
    nrow(ks),
    n_distinct(ks$Station),
    min(ks$Date),
    max(ks$Date),
    as.numeric(
      max(ks$Date) -
        min(ks$Date)
    ),
    sum(ks$n_images)
  )
)

objective2_summary

# ============================================================
# EXPORT
# ============================================================

write_csv(
  station_events,
  "KS_station_events.csv"
)

write_csv(
  events_month,
  "KS_events_month.csv"
)

write_csv(
  hourly_tbl,
  "KS_hourly_activity.csv"
)

write_csv(
  objective2_summary,
  "KS_objective2_summary.csv"
)
      
      
      
