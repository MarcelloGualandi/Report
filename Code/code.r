
## analisi esplorativa Sutai weekly forms 2026
## stato di avanzamento a sutai, weekly form
# =============================================================
# 1. SETUP
# =============================================================

library(tidyverse)
library(readxl)
library(lubridate)
library(janitor)
library(scales)

# install.packages("janitor")   # eseguilo solo se janitor non è installato

setwd("~/Desktop/Report_Claudio")

# Import Excel
wf <- read_excel("Weekly forms 2026.10.30.xlsx")

# Standardizza i nomi delle colonne
wf <- clean_names(wf)

# Controllo struttura
glimpse(wf)

# Controllo nomi colonne
names(wf)


# =============================================================
# 2. DATA QUALITY CHECK
# =============================================================

# ---------- dataset dimensions ----------

cat("\nDATASET DIMENSIONS\n")

n_records <- nrow(wf)
n_participants <- n_distinct(wf$id)

tibble(
  records = n_records,
  participants = n_participants
)


# ---------- missing values ----------

missing_summary <- wf %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "variable",
    values_to = "n_missing"
  ) %>%
  arrange(desc(n_missing))

missing_summary


# ---------- future / suspicious dates ----------

wf %>%
  filter(year(obs_date) > 2026)


# ---------- count suspicious dates ----------

wf %>%
  filter(year(obs_date) > 2026) %>%
  count(obs_date)


# ---------- ID participation ----------

wf %>%
  count(id, sort = TRUE)


# =============================================================
# 2.1 STANDARDIZE DATES
# =============================================================

# Nel file originale la data si chiama Obs.Date.
# Dopo clean_names() diventa obs_date.

wf_clean <- wf %>%
  mutate(
    obs_date_clean = case_when(
      year(obs_date) == 2029 ~ obs_date - years(3),
      TRUE ~ obs_date
    )
  )


# Controlliamo le date prima e dopo la correzione

wf_clean %>%
  summarise(
    first_date_original = min(obs_date, na.rm = TRUE),
    last_date_original = max(obs_date, na.rm = TRUE),
    first_date_clean = min(obs_date_clean, na.rm = TRUE),
    last_date_clean = max(obs_date_clean, na.rm = TRUE)
  )


# =============================================================
# 3. PROGRESS AGAINST PROPOSAL TARGETS
# =============================================================

target_forms <- 1650

progress_tbl <- tibble(
  forms_available = nrow(wf_clean),
  proposal_target = target_forms
) %>%
  mutate(
    progress_percent =
      round(
        forms_available / proposal_target * 100,
        1
      )
  )

progress_tbl


# =============================================================
# 4. PARTICIPATION ANALYSIS
# =============================================================

forms_per_herder <- wf_clean %>%
  count(id, sort = TRUE)

forms_per_herder


# ---------- participation summary ----------

forms_per_herder %>%
  summarise(
    n_herders = n(),
    min_forms = min(n),
    mean_forms = mean(n),
    median_forms = median(n),
    max_forms = max(n),
    sd_forms = sd(n)
  )


# ---------- low participation herders ----------

forms_per_herder %>%
  arrange(n)


# =============================================================
# 5. TEMPORAL COVERAGE
# =============================================================

coverage_tbl <- wf_clean %>%
  summarise(
    first_date = min(obs_date_clean, na.rm = TRUE),
    last_date = max(obs_date_clean, na.rm = TRUE),
    monitoring_days =
      as.numeric(
        last_date - first_date
      )
  )

coverage_tbl


# ---------- monthly reporting ----------

forms_by_month <- wf_clean %>%
  mutate(
    month = floor_date(
      obs_date_clean,
      "month"
    )
  ) %>%
  count(month)

forms_by_month


# ---------- plot ----------

ggplot(
  forms_by_month,
  aes(month, n)
) +
  geom_col() +
  theme_bw() +
  labs(
    x = "Month",
    y = "Number of forms",
    title = "Weekly forms submitted by month"
  )


# =============================================================
# 6. LOCATION QUALITY CHECK
# =============================================================

location_tbl <- wf_clean %>%
  count(locality, sort = TRUE)

location_tbl


# ---------- possible duplicated spellings ----------

location_tbl %>%
  arrange(locality)


# =============================================================
# 7. CARNIVORE OBSERVATIONS
# =============================================================

# ---------- check raw spellings ----------

wf_clean %>%
  count(carnivore, sort = TRUE)


# ---------- standardize names ----------

wf_clean <- wf_clean %>%
  mutate(
    carnivore_std = carnivore %>%
      str_squish() %>%
      str_to_lower() %>%
      na_if("")
  )


# ---------- standardize snow leopard / wolf ----------

wf_clean <- wf_clean %>%
  mutate(
    carnivore_std = case_when(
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


# ---------- carnivore observations ----------

carnivore_summary <- wf_clean %>%
  filter(
    !is.na(carnivore_std)
  ) %>%
  count(
    carnivore_std,
    sort = TRUE
  )

carnivore_summary


# ---------- number of forms with carnivore signs ----------

wf_clean %>%
  summarise(
    forms_with_carnivore =
      sum(!is.na(carnivore_std)),
    
    percent_forms =
      round(
        mean(!is.na(carnivore_std)) * 100,
        1
      )
  )


# =============================================================
# 8. NUMBER OF INDIVIDUALS OBSERVED
# =============================================================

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


# =============================================================
# 9. LIVESTOCK DEPREDATION
# =============================================================

# Dopo clean_names(), la colonna originale
# Killed.Species(KillSp)
# diventa:
# killed_species_kill_sp

# ---------- check field ----------

names(wf_clean)

# ---------- identify records with predation ----------

depredation <- wf_clean %>%
  filter(
    !is.na(killed_species_kill_sp)
  )

nrow(depredation)


# ---------- livestock species affected ----------

depredation %>%
  count(
    killed_species_kill_sp,
    sort = TRUE
  )


# ---------- by predator ----------

depredation %>%
  count(
    carnivore_std,
    killed_species_kill_sp,
    sort = TRUE
  )


# ---------- monthly depredation reports ----------

depredation %>%
  mutate(
    month = floor_date(
      obs_date_clean,
      "month"
    )
  ) %>%
  count(month)


# =============================================================
# 10. REPORT TABLES
# =============================================================

objective1_summary <- tibble(
  Indicator = c(
    "Participating herders",
    "Weekly forms available",
    "Proposal target forms",
    "Progress toward target (%)",
    "Monitoring start",
    "Monitoring end"
  ),
  
  Value = c(
    n_distinct(wf_clean$id),
    
    nrow(wf_clean),
    
    target_forms,
    
    round(
      nrow(wf_clean) /
        target_forms *
        100,
      1
    ),
    
    as.character(
      min(
        wf_clean$obs_date_clean,
        na.rm = TRUE
      )
    ),
    
    as.character(
      max(
        wf_clean$obs_date_clean,
        na.rm = TRUE
      )
    )
  )
)

objective1_summary


# =============================================================
# 11. EXPORT TABLES
# =============================================================

write_csv(
  objective1_summary,
  "objective1_summary.csv"
)

write_csv(
  forms_per_herder,
  "forms_per_herder.csv"
)

write_csv(
  carnivore_summary,
  "carnivore_summary.csv"
)


## grafici
carnivore_summary <- tibble(
  Species = c("Snow Leopard", "Wolf"),
  Observations = c(109, 76)
)

ggplot(carnivore_summary,
       aes(x = reorder(Species, Observations),
           y = Observations,
           fill = Species)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = Observations),
            hjust = -0.1,
            size = 5) +
  coord_flip() +
  scale_fill_manual(values = c(
    "Snow Leopard" = "#4575B4",
    "Wolf" = "#D73027"
  )) +
  theme_classic() +
  labs(
    title = "Carnivore observations reported by herders",
    x = NULL,
    y = "Number of observations"
  ) +
  theme(
    legend.position = "none",
    plot.title = element_text(face = "bold")
  )


##percentuali
carnivore_summary <- tibble(
  Species = c("Snow Leopard", "Wolf"),
  Observations = c(109, 76)
) %>%
  mutate(
    Percent = round(
      Observations / sum(Observations) * 100,
      1
    )
  )

ggplot(carnivore_summary,
       aes(x = "",
           y = Observations,
           fill = Species)) +
  geom_col(width = 1) +
  coord_polar("y") +
  geom_text(
    aes(
      label = paste0(Percent, "%")
    ),
    position = position_stack(vjust = 0.5),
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
    title = "Relative contribution of carnivore observations"
  )

## tipologia di bestiame predato
dep_species <- tibble(
  Livestock = c("Goat",
                "Sheep",
                "Cow",
                "Horse"),
  Events = c(48,36,14,12)
)

ggplot(dep_species,
       aes(x = reorder(Livestock, Events),
           y = Events)) +
  geom_col(
    fill = "#4D9221"
  ) +
  geom_text(
    aes(label = Events),
    hjust = -0.1,
    size = 4.5
  ) +
  coord_flip() +
  theme_classic() +
  labs(
    title = "Livestock affected by depredation events",
    x = NULL,
    y = "Number of events"
  )

## predatore per specie predata
predator_prey <- tibble(
  Carnivore = c("Snow Leopard",
                "Wolf",
                "Snow Leopard",
                "Snow Leopard",
                "Snow Leopard",
                "Wolf"),
  Livestock = c("Goat",
                "Sheep",
                "Cow",
                "Horse",
                "Sheep",
                "Goat"),
  Events = c(45,32,14,12,4,3)
)

ggplot(predator_prey,
       aes(x = Livestock,
           y = Events,
           fill = Carnivore)) +
  geom_col(
    position = "dodge"
  ) +
  geom_text(
    aes(label = Events),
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
    title = "Livestock species affected by each carnivore",
    x = "Livestock species",
    y = "Number of depredation events"
  )
