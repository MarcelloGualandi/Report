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

# ============================================================
# END
# ============================================================  
          
