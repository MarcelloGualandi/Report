# WORKFLOW

---
## Phase 1
The work was carried out by first conducting a review of previous proposals and reports to identify targets and indicators.
The next stage involved examining datasets and tables to understand how they were constructed and to check for any typographical errors, missing values or duplicates.

# Phase 2
I have calculated the duration of the monitoring after correcting some incorrect dates

````r
first_date <- min(
  wf_clean$obs_date_clean,
  na.rm = TRUE
)

last_date <- max(
  wf_clean$obs_date_clean,
  na.rm = TRUE
)

monitoring_days <- as.numeric(
  last_date - first_date
)

cat("\n===== MONITORING PERIOD =====\n")

cat(
  "Data iniziale:",
  format(first_date, "%d/%m/%Y"),
  "\n"
)

cat(
  "Data finale:",
  format(last_date, "%d/%m/%Y"),
  "\n"
)

cat(
  "Durata del periodo:",
  monitoring_days,
  "giorni\n"
)

````


I checked the number of farmers involved and the distribution of the monitoring forms amongst the participants.

````r
# ---------- dataset dimensions ----------

cat("\nDATASET DIMENSIONS\n")

n_records <- nrow(wf)
n_participants <- n_distinct(wf$id)

tibble(
  records = n_records,
  participants = n_participants
)

````

I then assessed the progress made against the proposal’s objectives
target_forms <- 1650

````r

progress_percent <-
  n_forms /
  target_forms *
  100

cat("\n===== PROGRESS AGAINST PROPOSAL TARGET =====\n")

cat(
  "Schede raccolte:",
  n_forms,
  "su",
  target_forms,
  "previste\n"
)

cat(
  "Avanzamento rispetto al target:",
  round(progress_percent, 1),
  "%\n"
)

````

I analysed the number of forms collected each month, assessing the trend over time in data collection

````r

forms_by_month <- wf_clean %>%
  mutate(
    month = floor_date(
      obs_date_clean,
      "month"
    )
  ) %>%
  count(month)

forms_by_month

````

<img width="463" height="531" alt="FormXmonths" src="https://github.com/user-attachments/assets/18fd049a-3589-48cb-9bdd-4bb85099e95e" />

I assessed how many questionnaires reported the presence of carnivores

````r
wf_clean <- wf_clean %>%
  mutate(
    carnivore_std = carnivore %>%
      str_squish() %>%
      str_to_lower() %>%
      na_if("")
  ) %>%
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

carnivore_summary <- wf_clean %>%
  filter(
    !is.na(carnivore_std)
  ) %>%
  count(
    carnivore_std,
    sort = TRUE
)

carnivore_summary


forms_with_carnivore <-
  sum(
    !is.na(wf_clean$carnivore_std)
  )

percent_carnivore_forms <-
  forms_with_carnivore /
  n_forms *
  100

cat("\n===== CARNIVORE OBSERVATIONS =====\n")

cat(
  "Schede con evidenze di carnivori:",
  forms_with_carnivore,
  "su",
  n_forms,
  "\n"
)

cat(
  "Percentuale di schede con evidenze di carnivori:",
  round(
    percent_carnivore_forms,
    1
  ),
  "%\n"
)

````

I then calculate the distribution by species

````r

snow_leopard_obs <- carnivore_summary %>%
  filter(
    carnivore_std == "Snow Leopard"
  ) %>%
  pull(n)

wolf_obs <- carnivore_summary %>%
  filter(
    carnivore_std == "Wolf"
  ) %>%
  pull(n)

total_carnivore_obs <-
  snow_leopard_obs +
  wolf_obs

snow_leopard_percent <-
  snow_leopard_obs /
  total_carnivore_obs *
  100

wolf_percent <-
  wolf_obs /
  total_carnivore_obs *
  100

cat(
  "Snow Leopard:",
  snow_leopard_obs,
  "osservazioni (",
  round(
    snow_leopard_percent,
    1
  ),
  "%)\n"
)

cat(
  "Wolf:",
  wolf_obs,
  "osservazioni (",
  round(
    wolf_percent,
    1
  ),
  "%)\n"
)

````
<img width="800" height="500" alt="%carnivori" src="https://github.com/user-attachments/assets/bed876bc-120b-400e-b1aa-d3e22630e6a7" />

<img width="800" height="500" alt="plot_zoom_png?width=994 height=632" src="https://github.com/user-attachments/assets/7066e616-91ef-448f-ada0-b6f471f35431" />

I then analysed the predation events

````r

n_depredation <-
  nrow(depredation)

cat("\n===== LIVESTOCK DEPREDATION =====\n")

cat(
  "Eventi di predazione:",
  n_depredation,
  "\n"
)

````

### 110 predation records

I then examined the livestock involved 

````r

livestock_summary <- depredation %>%
  count(
    killed_species_kill_sp,
    sort = TRUE
  )

livestock_summary

goat_events <- livestock_summary %>%
  filter(
    str_detect(
      str_to_lower(
        killed_species_kill_sp
      ),
      "goat"
    )
  ) %>%
  pull(n)

sheep_events <- livestock_summary %>%
  filter(
    str_detect(
      str_to_lower(
        killed_species_kill_sp
      ),
      "sheep"
    )
  ) %>%
  pull(n)

cow_events <- livestock_summary %>%
  filter(
    str_detect(
      str_to_lower(
        killed_species_kill_sp
      ),
      "cow|cattle"
    )
  ) %>%
  pull(n)

horse_events <- livestock_summary %>%
  filter(
    str_detect(
      str_to_lower(
        killed_species_kill_sp
      ),
      "horse"
    )
  ) %>%
  pull(n)


cat("\n===== LIVESTOCK SPECIES AFFECTED =====\n")

cat(
  "Goat:",
  goat_events,
  "eventi\n"
)

cat(
  "Sheep:",
  sheep_events,
  "eventi\n"
)

cat(
  "Cow:",
  cow_events,
  "eventi\n"
)

cat(
  "Horse:",
  horse_events,
  "eventi\n"
)

````

<img width="800" height="450" alt="bestiame predato" src="https://github.com/user-attachments/assets/3b950a17-7bb8-495c-ac5f-fdd47430d8fb" />

I then matched each prey to the predator it was associated with

````r

predator_prey <- depredation %>%
  count(
    carnivore_std,
    killed_species_kill_sp,
    sort = TRUE
  )

predator_prey

# Snow leopard predation on goats

snow_goat <- depredation %>%
  filter(
    carnivore_std == "Snow Leopard",
    str_detect(
      str_to_lower(
        killed_species_kill_sp
      ),
      "goat"
    )
  ) %>%
  nrow()

## same for each prey

````

<img width="850" height="500" alt="predatore per specie predata" src="https://github.com/user-attachments/assets/065b5901-ae8a-41a8-bb1d-3df3a82bf0d3" />

## Khork Serk

After checking the data and calculating the number of respondents and the progress made in relation to the proposal, I examined the respondents’ profiles

````r

at("\n===== RESPONDENT PROFILE =====\n")

cat(
  "Età media:",
  round(
    mean(
      q$age,
      na.rm = TRUE
    ),
    1
  ),
  "anni\n"
)

cat(
  "Età mediana:",
  median(
    q$age,
    na.rm = TRUE
  ),
  "anni\n"
)

cat(
  "Età minima:",
  min(
    q$age,
    na.rm = TRUE
  ),
  "anni\n"
)

cat(
  "Età massima:",
  max(
    q$age,
    na.rm = TRUE
  ),
  "anni\n"
)

````
<img width="655" height="292" alt="age_median" src="https://github.com/user-attachments/assets/482f035f-b0bf-4632-9bc4-41963d369596" />

I went to inspect the livestock owned by the herders, calculating the percentage of each species out of the total

````r

livestock_tbl <- q %>%
  summarise(
    Goats =
      sum(
        goats_owned,
        na.rm = TRUE
      ),

    Sheep =
      sum(
        sheep_owned,
        na.rm = TRUE
      ),

    Horses =
      sum(
        horses_owned,
        na.rm = TRUE
      ),

    Yaks =
      sum(
        yaks_owned,
        na.rm = TRUE
      ),

    Cattle =
      sum(
        cattle_owned,
        na.rm = TRUE
      ),

    Camels =
      sum(
        camels_owned,
        na.rm = TRUE
      )
  ) %>%
  pivot_longer(
    everything(),
    names_to = "Livestock",
    values_to = "N"
  )

livestock_tbl

````
<img width="520" height="477" alt="livestock_By_herders" src="https://github.com/user-attachments/assets/58516a1c-0749-43f6-992d-be5ec65e82b7" />


````r

# Calculating the number of days during which livestock are potentially exposed to carnivores.

exposure_summary <- q %>%
  summarise(
    mean_days =
      mean(
        n_days_outdoor,
        na.rm = TRUE
      ),

    median_days =
      median(
        n_days_outdoor,
        na.rm = TRUE
      ),

    min_days =
      min(
        n_days_outdoor,
        na.rm = TRUE
      ),

    max_days =
      max(
        n_days_outdoor,
        na.rm = TRUE
      )
  )

exposure_summary

# Number of respondents who use each of the main mitigation strategies.

mitigation_tbl <- tibble(

  Practice = c(
    "Dogs",
    "Lighting",
    "Predator-proof corrals",
    "Wolf scaring devices"
  ),

  Users = c(

    sum(
      q$dogs == 1,
      na.rm = TRUE
    ),

    sum(
      q$light_nearhouse == 1 |
        q$light_grazing_area == 1,
      na.rm = TRUE
    ),

    sum(
      q$proof_corral_nearhouse == 1 |
        q$proof_corral_grazing_area == 1,
      na.rm = TRUE
    ),

    sum(
      q$wolf_scare_nearhouse == 1 |
        q$wolf_scare_grazing_area == 1,
      na.rm = TRUE
    )
  )
) %>%

  mutate(
    Percent =
      round(
        Users /
          nrow(q) *
          100,
        1
      )
  )

mitigation_tbl

````
<img width="994" height="594" alt="use_of_mitigationMisureas" src="https://github.com/user-attachments/assets/f30d656a-5a68-4322-b3be-8ef44468522a" />

I began to assess the herders’ perceptions of carnivores and their attitudes towards them

````r
presence_tbl <- tibble(

  Species = c(
    "Snow Leopard",
    "Wolf",
    "Wolverine",
    "Lynx",
    "Pallas's Cat"
  ),

  Presence = c(

    sum(
      q$sl_presence == 1,
      na.rm = TRUE
    ),

    sum(
      q$wolf_pres == 1,
      na.rm = TRUE
    ),

    sum(
      q$wolverine_pres == 1,
      na.rm = TRUE
    ),

    sum(
      q$lynx_pres == 1,
      na.rm = TRUE
    ),

    sum(
      q$pallas_cat_pres == 1,
      na.rm = TRUE
    )
  )
) %>%

  mutate(
    Percent =
      round(
        Presence /
          nrow(q) *
          100,
        1
      )
  )

presence_tbl


cat("\n===== PERCEIVED CARNIVORE PRESENCE =====\n")

presence_tbl %>%
  mutate(
    Result =
      paste0(
        Species,
        ": ",
        Presence,
        "/",
        nrow(q),
        " respondents (",
        Percent,
        "%)"
      )
  ) %>%
  pull(Result) %>%
  cat(
    sep = "\n"
  )

````
<img width="520" height="477" alt="perceived_presenceOfCarnivores" src="https://github.com/user-attachments/assets/30495af8-6033-4425-bead-5bebf38fb4e6" />

````r
attitude_tbl <- tibble(

  Species = c(
    "Snow Leopard",
    "Wolf",
    "Wolverine",
    "Lynx",
    "Pallas's Cat"
  ),

  Mean_Attitude = c(

    mean(
      q$sl_attitude,
      na.rm = TRUE
    ),

    mean(
      q$wolf_att,
      na.rm = TRUE
    ),

    mean(
      q$wolverine_att,
      na.rm = TRUE
    ),

    mean(
      q$lynx_att,
      na.rm = TRUE
    ),

    mean(
      q$pallas_cat_att,
      na.rm = TRUE
    )
  )
)

attitude_tbl

cat("\n===== ATTITUDES TOWARD CARNIVORES =====\n")

cat(
  "Snow Leopard:",
  round(
    attitude_tbl$Mean_Attitude[
      attitude_tbl$Species ==
        "Snow Leopard"
    ],
    1
  ),
  "\n"
)

cat(
  "Wolf:",
  round(
    attitude_tbl$Mean_Attitude[
      attitude_tbl$Species ==
        "Wolf"
    ],
    1
  ),
  "\n"
)

````
<img width="520" height="477" alt="Attitude_to_Carn" src="https://github.com/user-attachments/assets/fffacbc5-ee3e-4824-86a3-a569aee89cbf" />


I will then go on to assess the impact of snow leopards and wolves on pastoral activities in the Khork area, The aim is also to make a direct comparison of the losses attributed tosnow leopards and wolves and to identify any differences in the composition of predation.

The first finding concerns the total number of animals lost in therecorded predation incidents.

````r

total_losses <- dep %>%
  summarise(
    Total_losses =
      sum(Losses)
  )

total_losses


````

246 total losses

<img width="994" height="482" alt="Livestock losses by category" src="https://github.com/user-attachments/assets/70a9293d-4676-4e73-a8d9-7ffad32760ff" />



The losses are then aggregated according to the predator to which they have been attributed. This analysis makes it possible to identify which predators are associated with the highest number of lost animals.


````r

loss_by_predator <- dep %>%
  group_by(Predator) %>%
  summarise(
    Total_losses =
      sum(Losses)
  ) %>%
  arrange(
    desc(Total_losses)
  )

loss_by_predator

````

<img width="994" height="454" alt="Livestock losses attributed to each predator" src="https://github.com/user-attachments/assets/670aef60-fcba-4459-9772-46f7ab470cc3" />

I then checked which predator each prey species is associated with

````r

predator_prey <- dep %>%
  group_by(
    Predator,
    Livestock
  ) %>%
  summarise(
    Losses =
      sum(Losses),
    .groups = "drop"
  )

predator_prey

````

<img width="994" height="454" alt="Livestock losses attributed to each predator" src="https://github.com/user-attachments/assets/4e4d3b95-f755-4f32-badb-fc177cdc6918" />

A direct comparison is carried out of the losses attributed to the two species, the snow leopard and the wolf.

````r

comparison <- dep %>%
  filter(
    Predator %in%
      c(
        "Snow Leopard",
        "Wolf"
      )
  ) %>%
  group_by(Predator) %>%
  summarise(
    Losses =
      sum(Losses)
  )

comparison

````

<img width="994" height="538" alt="livestockLossesByPredator" src="https://github.com/user-attachments/assets/9640afe4-9595-46ff-9a0c-f059282bf206" />

I have calculated the losses for each farmer, to see whether the losses are spread evenly or whether some are more severely affected

````r
loss_by_herder <- dep %>%
  group_by(ID) %>%
  summarise(
    Total_losses =
      sum(Losses)
  ) %>%
  arrange(
    desc(Total_losses)
  )

loss_by_herder

````

<img width="994" height="398" alt="Livestock losses by respondent" src="https://github.com/user-attachments/assets/45a6364d-a7cc-45b8-9d36-6e94326a7466" />

# I then analysed the data from the weekly monitoring

I have calculated the time coverage of the monitoring and the farmers’ participation. I have also calculated the number of data sheets per month

<img width="520" height="481" alt="weeklyFormsByMonths" src="https://github.com/user-attachments/assets/db665326-f98f-4cc5-9f49-83ed6828d35c" />

effort: the distance covered during the monitoring transects was also quantified.

````r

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

````

The records in which a carnivore sighting has been recorded are then selected.

````r

carnivore_summary <- wf_clean %>%
  filter(
    !is.na(carnivore_std)
  ) %>%
  count(
    carnivore_std,
    sort = TRUE
  )

carnivore_summary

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

````

number of individuals observed

````r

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

````

<img width="994" height="342" alt="Carnivore observations reported by herders" src="https://github.com/user-attachments/assets/83e3db38-cc85-42a3-8eec-ca7beb734f81" />


To examine the spatial distribution of the observations, the observed species is cross-referenced with the location.

````r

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

````

i analysed predation incidents, the livestock involved and the relationships between prey and predator

````r

depredation <- wf_clean %>%
  filter(
    !is.na(
      killed_species_kill_sp
    )
  )

nrow(depredation)

depredation %>%
  count(
    killed_species_kill_sp,
    sort = TRUE
  )

depredation %>%
  count(
    carnivore_std,
    killed_species_kill_sp,
    sort = TRUE
  )

````

<img width="994" height="258" alt="Livestock species affected by each carnivore" src="https://github.com/user-attachments/assets/158f1bbd-5857-4ddd-9c83-cbc3280d0e20" />

## Sutai cameratrapping analysis

I have checked the dataset

I have checked the time range covered by the dataset

````r

range(
  su$Date,
  na.rm = TRUE
)

range(
  su$DateTimeOriginal,
  na.rm = TRUE
)

````

number of events recorded by each station

````r

su %>%
  count(
    Station,
    sort = TRUE
  )

````

# Independent events
In the dataset, each row is treated as an independent event. The total number of events is therefore calculated as the number of rows.

````r

events_tbl <- tibble(
  Independent_events =
    nrow(su)
)

events_tbl

````

In addition to the number of independent events, the total number of photographs associated with the events is calculated.

````r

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

````

The number of stations that have recorded at least one snow leopard sighting is calculated.

````r

station_summary <- su %>%
  summarise(
    Stations_with_detections =
      n_distinct(Station)
  )

station_summary

````

The number of events recorded by each station is calculated.

````r

station_events <- su %>%
  count(
    Station,
    sort = TRUE
  )

station_events

````

<img width="826" height="404" alt="carnivore_obs_bylocaliti" src="https://github.com/user-attachments/assets/0f2597c6-735b-4f16-b20d-cf4f5ed0842e" />


Calculate the hourly activity of Snow Leopard records, This makes it possible to describe the daily pattern of the readings.

````r

hourly_tbl <- su %>%
  mutate(
    Hour =
      hour(
        DateTimeOriginal
      )
  ) %>%
  count(Hour)

hourly_tbl

peak_hour <- hourly_tbl %>%
  slice_max(
    n,
    n = 1,
    with_ties = FALSE
  )

cat(
  "Il maggior numero di rilevazioni è stato registrato alle ore ",
  sprintf(
    "%02d:00",
    peak_hour$Hour
  ),
  ", con ",
  peak_hour$n,
  " eventi.\n",
  sep = ""
)

````

<img width="944" height="371" alt="SL_activityPattern" src="https://github.com/user-attachments/assets/d86c3eea-7e9e-4a17-b48d-3417e24582eb" />

# Khork serk cameratrapping analysis

The same analyses were conducted for the Khork area

<img width="690" height="393" alt="Independent snow leopard events by station" src="https://github.com/user-attachments/assets/5cd43bc0-a3f8-4c81-9863-4561b9d9c19e" />


<img width="690" height="365" alt="Monthly snow leopard detections" src="https://github.com/user-attachments/assets/9ee9002d-4643-4676-a2ac-f4597f81b675" />


<img width="655" height="348" alt="Snow leopard activity pattern" src="https://github.com/user-attachments/assets/9c5d6fc1-667b-4651-a457-fdfdb5818aa2" />

