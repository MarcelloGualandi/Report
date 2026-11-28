# ============================================================
# KHORK SERK
# WEEKLY MONITORING ANALYSIS 2026
# OBJECTIVE 1
# ============================================================

library(tidyverse)
library(readxl)
library(lubridate)
library(janitor)

# ============================================================
# 1. IMPORT
# ============================================================

wf <- read_excel(
  "quesionnaires.answers-Khork Serk.xlsx",
  sheet = "Weekly.Format-2026.09.01"
) %>%
  clean_names()

glimpse(wf)

# ============================================================
# 2. DATA QUALITY CHECK
# ============================================================

# Dimensions

nrow(wf)
n_distinct(wf$id)

# Missing values

missing_summary <- wf %>%
  summarise(
    across(
      everything(),
      ~sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "n_missing"
  ) %>%
  arrange(desc(n_missing))

missing_summary

# Forms per herder

forms_per_herder <- wf %>%
  count(id, sort = TRUE)

forms_per_herder

# ------------------------------------------------------------
# Future dates
# ------------------------------------------------------------

wf %>%
  filter(year(obs_date) > 2026)

wf %>%
  filter(year(obs_date) > 2026) %>%
  count(obs_date)

# ------------------------------------------------------------
# Correct obvious date errors
# ------------------------------------------------------------

wf_clean <- wf %>%
  mutate(
    obs_date_clean =
      case_when(
        year(obs_date) == 2029 ~ obs_date - years(3),
        TRUE ~ obs_date
      )
  )

# ============================================================
# 3. PARTICIPATION
# ============================================================

participation_summary <- forms_per_herder %>%
  summarise(
    participants = n(),
    min_forms = min(n),
    mean_forms = mean(n),
    median_forms = median(n),
    max_forms = max(n),
    sd_forms = sd(n)
  )

participation_summary

# ============================================================
# 4. TEMPORAL COVERAGE
# ============================================================

coverage_tbl <- wf_clean %>%
  summarise(
    first_date =
      min(obs_date_clean),
    last_date =
      max(obs_date_clean),
    monitoring_days =
      as.numeric(
        last_date -
          first_date
      )
  )

coverage_tbl

# ------------------------------------------------------------
# Monthly forms
# ------------------------------------------------------------

forms_by_month <- wf_clean %>%
  mutate(
    month =
      floor_date(
        obs_date_clean,
        "month"
      )
  ) %>%
  count(month)

forms_by_month

ggplot(
  forms_by_month,
  aes(month, n)
) +
  geom_col(fill = "steelblue") +
  theme_bw() +
  labs(
    title = "Weekly forms by month",
    x = NULL,
    y = "Number of forms"
  )

# ============================================================
# 5. MONITORING EFFORT
# ============================================================

effort_summary <- wf_clean %>%
  summarise(
    total_transect_km =
      sum(
        transect_length_km,
        na.rm = TRUE
      ),
    mean_transect_km =
      mean(
        transect_length_km,
        na.rm = TRUE
      ),
    median_transect_km =
      median(
        transect_length_km,
        na.rm = TRUE
      ),
    max_transect_km =
      max(
        transect_length_km,
        na.rm = TRUE
      )
  )

effort_summary

# effort by respondent

effort_by_herder <- wf_clean %>%
  group_by(id) %>%
  summarise(
    total_km =
      sum(
        transect_length_km,
        na.rm = TRUE
      )
  ) %>%
  arrange(desc(total_km))

effort_by_herder

# ============================================================
# 6. LOCATIONS
# ============================================================

location_tbl <- wf_clean %>%
  count(locality,
        sort = TRUE)

location_tbl

# quality check

location_tbl %>%
  arrange(locality)

# ============================================================
# 7. STANDARDIZE CARNIVORES
# ============================================================

wf_clean <- wf_clean %>%
  mutate(
    carnivore_std =
      carnivore %>%
      str_squish() %>%
      str_to_lower() %>%
      na_if("")
  )

wf_clean <- wf_clean %>%
  mutate(
    carnivore_std =
      case_when(
        str_detect(
          carnivore_std,
          "snow"
        ) ~ "Snow Leopard",
        
        str_detect(
          carnivore_std,
          "wolf"
        ) ~ "Wolf",
        
        TRUE ~ carnivore_std
      )
  )

wf_clean %>%
  count(carnivore_std)

# ============================================================
# 8. CARNIVORE OBSERVATIONS
# ============================================================

carnivore_summary <- wf_clean %>%
  filter(
    !is.na(carnivore_std)
  ) %>%
  count(
    carnivore_std,
    sort = TRUE
  )

carnivore_summary

# percentage of forms

wf_clean %>%
  summarise(
    forms_with_carnivore =
      sum(
        !is.na(carnivore_std)
      ),
    percent_forms =
      round(
        mean(
          !is.na(carnivore_std)
        ) * 100,
        1
      )
  )

# ------------------------------------------------------------
# Individuals observed
# ------------------------------------------------------------

wf_clean %>%
  filter(
    !is.na(carnivore_std)
  ) %>%
  group_by(carnivore_std) %>%
  summarise(
    observations = n(),
    mean_individuals =
      mean(
        n_of_individuals,
        na.rm = TRUE
      ),
    median_individuals =
      median(
        n_of_individuals,
        na.rm = TRUE
      ),
    max_individuals =
      max(
        n_of_individuals,
        na.rm = TRUE
      )
  )

# ============================================================
# 9. CARNIVORE OBSERVATIONS BY LOCALITY
# ============================================================

obs_by_locality <- wf_clean %>%
  filter(
    !is.na(carnivore_std)
  ) %>%
  count(
    locality,
    carnivore_std,
    sort = TRUE
  )

obs_by_locality

# ============================================================
# 10. CARNIVORE OBSERVATIONS BY MONTH
# ============================================================

obs_by_month <- wf_clean %>%
  filter(
    !is.na(carnivore_std)
  ) %>%
  mutate(
    month =
      floor_date(
        obs_date_clean,
        "month"
      )
  ) %>%
  count(
    month,
    carnivore_std
  )

obs_by_month

# ============================================================
# 11. DEPREDATION EVENTS
# ============================================================

depredation <- wf_clean %>%
  filter(
    !is.na(
      killed_species_kill_sp
    )
  )

nrow(depredation)

# ------------------------------------------------------------
# Livestock affected
# ------------------------------------------------------------

depredation %>%
  count(
    killed_species_kill_sp,
    sort = TRUE
  )

# ------------------------------------------------------------
# Predator x Prey
# ------------------------------------------------------------

depredation %>%
  count(
    carnivore_std,
    killed_species_kill_sp,
    sort = TRUE
  )

# ------------------------------------------------------------
# Monthly depredation
# ------------------------------------------------------------

depredation %>%
  mutate(
    month =
      floor_date(
        obs_date_clean,
        "month"
      )
  ) %>%
  count(month)

# ============================================================
# 12. WEATHER CHECK
# ============================================================

wf_clean %>%
  mutate(
    wheather =
      str_to_title(
        wheather
      )
  ) %>%
  count(wheather)

# ============================================================
# 13. SUMMARY TABLE FOR REPORT
# ============================================================

objective1_summary <- tibble(
  Indicator = c(
    "Participating herders",
    "Weekly forms",
    "Monitoring start",
    "Monitoring end",
    "Monitoring duration (days)",
    "Total transect km"
  ),
  Value = c(
    n_distinct(wf_clean$id),
    nrow(wf_clean),
    as.character(
      min(
        wf_clean$obs_date_clean
      )
    ),
    as.character(
      max(
        wf_clean$obs_date_clean
      )
    ),
    coverage_tbl$monitoring_days,
    round(
      effort_summary$total_transect_km,
      1
    )
  )
)

objective1_summary

# ============================================================
# EXPORT
# ============================================================

write_csv(
  objective1_summary,
  "KS_weekly_summary.csv"
)

write_csv(
  carnivore_summary,
  "KS_carnivore_summary.csv"
)

write_csv(
  obs_by_locality,
  "KS_obs_by_locality.csv"
)

write_csv(
  effort_by_herder,
  "KS_effort_by_herder.csv"
)

## figures
carnivore_summary <- tibble(
  Species = c(
    "Wolf",
    "Snow Leopard"
  ),
  Observations = c(
    22,
    16
  )
)

ggplot(
  carnivore_summary,
  aes(
    x = reorder(
      Species,
      Observations
    ),
    y = Observations,
    fill = Species
  )
) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = Observations),
    hjust = -0.1,
    size = 5
  ) +
  coord_flip() +
  scale_fill_manual(
    values = c(
      "Snow Leopard" = "#4575B4",
      "Wolf" = "#D73027"
    )
  ) +
  theme_classic() +
  labs(
    title = "Carnivore observations reported by herders",
    x = NULL,
    y = "Number of observations"
  ) +
  theme(
    legend.position = "none"
  )
        
## 2. Relative contribution of carnivore observations 
carnivore_summary <- tibble(
  Species = c(
    "Wolf",
    "Snow Leopard"
  ),
  Observations = c(
    22,
    16
  )
) %>%
  mutate(
    Percent =
      round(
        Observations /
          sum(Observations) * 100,
        1
      )
  )

ggplot(
  carnivore_summary,
  aes(
    x = "",
    y = Observations,
    fill = Species
  )
) +
  geom_col(width = 1) +
  coord_polar("y") +
  geom_text(
    aes(
      label =
        paste0(
          Percent,
          "%"
        )
    ),
    position =
      position_stack(
        vjust = 0.5
      ),
    color = "white",
    size = 5
  ) +
  scale_fill_manual(
    values = c(
      "Snow Leopard" = "#4575B4",
      "Wolf" = "#D73027"
    )
  ) +
  theme_void() +
  labs(
    title =
      "Relative contribution of carnivore observations"
  ) 

## 3. Livestock affected by depredation events
dep_species <- tibble(
  Livestock = c(
    "Goat",
    "Horse",
    "Sheep",
    "Yak"
  ),
  Events = c(
    5,
    2,
    2,
    2
  )
)

ggplot(
  dep_species,
  aes(
    x =
      reorder(
        Livestock,
        Events
      ),
    y = Events
  )
) +
  geom_col(
    fill = "#4D9221"
  ) +
  geom_text(
    aes(label = Events),
    hjust = -0.1
  ) +
  coord_flip() +
  theme_classic() +
  labs(
    title =
      "Livestock affected by depredation events",
    x = NULL,
    y = "Number of events"
  )

## 4. Livestock species affected by each carnivore
predator_prey <- tibble(
  Carnivore = c(
    "Snow Leopard",
    "Wolf",
    "Wolf",
    "Wolf",
    "Wolf"
  ),
  Livestock = c(
    "Goat",
    "Goat",
    "Horse",
    "Sheep",
    "Yak"
  ),
  Events = c(
    4,
    1,
    2,
    2,
    2
  )
)

ggplot(
  predator_prey,
  aes(
    x = Livestock,
    y = Events,
    fill = Carnivore
  )
) +
  geom_col(
    position = "dodge"
  ) +
  geom_text(
    aes(
      label = Events
    ),
    position =
      position_dodge(
        width = 0.9
      ),
    vjust = -0.3
  ) +
  scale_fill_manual(
    values = c(
      "Snow Leopard" = "#4575B4",
      "Wolf" = "#D73027"
    )
  ) +
  theme_classic() +
  labs(
    title =
      "Livestock species affected by each carnivore",
    x = "Livestock species",
    y = "Number of events"
  )

## obs carnivores by month
ggplot(
  obs_by_month,
  aes(
    x = month,
    y = n,
    fill = carnivore_std
  )
) +
  geom_col(
    position = "dodge"
  ) +
  geom_text(
    aes(label = n),
    position = position_dodge(0.9),
    vjust = -0.3
  ) +
  scale_fill_manual(
    values = c(
      "Snow Leopard" = "#4575B4",
      "Wolf" = "#D73027"
    )
  ) +
  theme_classic() +
  labs(
    title = "Monthly carnivore observations",
    x = NULL,
    y = "Number of observations",
    fill = "Species"
  )
# ============================================================
# END
# ============================================================  
          
