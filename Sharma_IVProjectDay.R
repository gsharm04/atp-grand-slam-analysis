# ===============================
# PACKAGES
# ===============================
install.packages(c("tidyverse", "janitor", "lubridate", "zoo", "viridis"))
library(tidyverse)
library(janitor)
library(lubridate)
library(zoo)
library(viridis)

# ===============================
# WORKING DIRECTORY
# ===============================
setwd("~/Desktop/IV Project Day") # make sure CSVs are here

# ===============================
# LOAD DATA
# ===============================
file_list <- list.files(pattern = "^atp_matches_.*\\.csv$", full.names = TRUE)
file_list <- file_list[!grepl("\\(1\\)", file_list)] # remove duplicates

atp <- file_list %>%
  map_df(~ read_csv(.x, show_col_types = FALSE)) %>%
  clean_names()

# ===============================
# DATA CLEANING
# ===============================
atp <- atp %>%
  mutate(
    tourney_date = ymd(as.character(tourney_date)),
    year = year(tourney_date)
  )

# Grand Slam finals only
gs_finals <- atp %>%
  filter(tourney_level == "G", round == "F") %>%
  mutate(
    decade = floor(year / 10) * 10,
    serve_win_pct = (w_1st_won + w_2nd_won) / w_svpt,
    match_pace = minutes / w_sv_gms,
    aces_per_min = w_ace / minutes,
    first_serve_pct = w_1st_in / w_svpt,
    age_group = ifelse(winner_age < median(winner_age, na.rm = TRUE),
                       "Younger", "Older")
  )

# 5-year rolling average of winner age
gs_finals <- gs_finals %>%
  arrange(year) %>%
  mutate(age_rolling5 = rollmean(winner_age, 5, fill = NA, align = "right"))

# ===============================
# PLOTS
# ===============================

# Champion Age Over Time
ggplot(gs_finals, aes(x = year, y = winner_age)) +
  geom_point(alpha = 0.6, color = "springgreen4") +
  geom_smooth(method = "loess", se = FALSE, color = "skyblue1", linewidth = 1.2) +
  labs(x = "Year", y = "Winner Age") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank())

# Champion Age Distribution by Decade
ggplot(gs_finals, aes(x = factor(decade), y = winner_age)) +
  geom_boxplot(fill = "skyblue", color = "darkblue") +
  labs(x = "Decade", y = "Winner Age") +
  theme_minimal() +
  theme(panel.grid = element_blank())

# Count of Young Champions (<22)
gs_finals %>%
  mutate(young = winner_age < 22) %>%
  group_by(year) %>%
  summarise(young_champ = sum(young), .groups = "drop") %>%
  ggplot(aes(x = year, y = young_champ)) +
  geom_col(fill = "springgreen4") +
  labs(x = "Year", y = "Number of Young Winners") +
  theme_minimal(base_size = 14)

# Champion Age by Surface
ggplot(gs_finals, aes(x = surface, y = winner_age, fill = surface)) +
  geom_violin(trim = FALSE, alpha = 0.6) +
  geom_jitter(width = 0.2, alpha = 0.5) +
  labs(x = "Surface", y = "Winner Age", size = "Winner Age") +
  scale_fill_manual(values = c("Clay" = "#D2691E", "Grass" = "#228B22", "Hard" = "#1E90FF")) +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank())

# Serve Efficiency vs Age
ggplot(gs_finals, aes(x = winner_age, y = serve_win_pct, color = winner_age)) +
  geom_point(alpha = 0.7, size = 2) +
  scale_color_viridis_c(option = "plasma") +
  labs(x = "Winner Age", y = "Total Serve Points Won %", color = "Winner Age") +
  theme_minimal(base_size = 14) +
  theme(panel.grid = element_blank())

# 5-Year Rolling Average Age
ggplot(gs_finals, aes(x = year, y = age_rolling5)) +
  geom_line(linewidth = 1.2, color = "steelblue") +
  labs(title = "5-Year Rolling Average of Champion Age", x = "Year", y = "Rolling Avg Age") +
  theme_minimal(base_size = 14)

# Younger vs Older Champions: Aces
ggplot(gs_finals, aes(x = age_group, y = w_ace, fill = age_group)) +
  geom_boxplot() +
  labs(title = "Aces: Younger vs Older Champions", x = "", y = "Aces") +
  theme_minimal(base_size = 14) +
  theme(legend.position = "none")

