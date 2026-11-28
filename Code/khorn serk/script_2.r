Predazioni KHORK

# ============================================================
# KHORK SERK
# LIVESTOCK DEPREDATION ANALYSIS 2026
# OBJECTIVE 1
# ============================================================

library(tidyverse)
library(readxl)
library(scales)

# ============================================================
# 1. IMPORT
# ============================================================

dep <- read_excel(
  "quesionnaires.answers-Khork Serk.xlsx",
  sheet = "depredation.clean.2026"
)

glimpse(dep)

# ============================================================
# 2. DATA QUALITY CHECK
# ============================================================

nrow(dep)

n_distinct(dep$ID)

dep %>%
  count(ID)

missing_summary <- dep %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  )

missing_summary

# ============================================================
# 3. TOTAL LOSSES
# ============================================================

total_losses <- dep %>%
  summarise(
    Total_losses =
      sum(Losses)
  )

total_losses

# ============================================================
# 4. LOSSES BY PREDATOR
# ============================================================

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

# GRAPH

ggplot(
  loss_by_predator,
  aes(
    x = reorder(
      Predator,
      Total_losses
    ),
    y = Total_losses
  )
) +
  geom_col(
    fill = "#d73027"
  ) +
  coord_flip() +
  geom_text(
    aes(
      label = Total_losses
    ),
    hjust = -0.1
  ) +
  theme_classic() +
  labs(
    title = "Livestock losses by predator",
    x = NULL,
    y = "Number of animals lost"
  )

# ============================================================
# 5. LOSSES BY LIVESTOCK CATEGORY
# ============================================================

loss_by_livestock <- dep %>%
  group_by(Livestock) %>%
  summarise(
    Total_losses =
      sum(Losses)
  ) %>%
  arrange(
    desc(Total_losses)
  )

loss_by_livestock

ggplot(
  loss_by_livestock,
  aes(
    x = reorder(
      Livestock,
      Total_losses
    ),
    y = Total_losses
  )
) +
  geom_col(
    fill = "#4575B4"
  ) +
  coord_flip() +
  geom_text(
    aes(
      label = Total_losses
    ),
    hjust = -0.1
  ) +
  theme_classic() +
  labs(
    title = "Livestock losses by category",
    x = NULL,
    y = "Number of animals lost"
  )

# ============================================================
# 6. PREDATOR × LIVESTOCK MATRIX
# ============================================================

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

# DODGED BARPLOT

ggplot(
  predator_prey,
  aes(
    x = Livestock,
    y = Losses,
    fill = Predator
  )
) +
  geom_col(
    position = "dodge"
  ) +
  theme_classic() +
  labs(
    title = "Livestock losses attributed to each predator",
    x = "Livestock category",
    y = "Losses"
  )

# HEATMAP

ggplot(
  predator_prey,
  aes(
    x = Livestock,
    y = Predator,
    fill = Losses
  )
) +
  geom_tile(
    color = "white"
  ) +
  geom_text(
    aes(
      label = Losses
    )
  ) +
  scale_fill_gradient(
    low = "white",
    high = "#d73027"
  ) +
  theme_minimal() +
  labs(
    title = "Predator-livestock interaction matrix"
  )

# ============================================================
# 7. LOSSES BY HERDER
# ============================================================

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

ggplot(
  loss_by_herder,
  aes(
    x = reorder(
      ID,
      Total_losses
    ),
    y = Total_losses
  )
) +
  geom_col(
    fill = "#4d9221"
  ) +
  coord_flip() +
  geom_text(
    aes(
      label = Total_losses
    ),
    hjust = -0.1
  ) +
  theme_classic() +
  labs(
    title = "Livestock losses by respondent",
    x = NULL,
    y = "Number of animals lost"
  )

# ============================================================
# 8. SNOW LEOPARD vs WOLF
# ============================================================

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

ggplot(
  comparison,
  aes(
    x = Predator,
    y = Losses,
    fill = Predator
  )
) +
  geom_col() +
  geom_text(
    aes(
      label = Losses
    ),
    vjust = -0.3
  ) +
  theme_classic() +
  scale_fill_manual(
    values = c(
      "Snow Leopard" = "#4575B4",
      "Wolf" = "#d73027"
    )
  ) +
  theme(
    legend.position = "none"
  )

# ============================================================
# 9. EXPORT TABLES
# ============================================================

write_csv(
  loss_by_predator,
  "KS_loss_by_predator.csv"
)

write_csv(
  loss_by_livestock,
  "KS_loss_by_livestock.csv"
)

write_csv(
  predator_prey,
  "KS_predator_prey.csv"
)

write_csv(
  loss_by_herder,
  "KS_loss_by_herder.csv"
)

# ============================================================
# END
# ============================================================
