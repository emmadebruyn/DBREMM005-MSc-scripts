library(dplyr)
library(ggplot2)
library(lubridate)
library(readr)
library(scales)

# Paths (make these relative in your repo)
whale_path <- "data/whales/dens_complete_with_dates.csv"
fig_dir <- "figures/whales_vs_ice"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

# Load whale data
whales <- read_csv(whale_path) %>%
  mutate(
    Date = mdy(Date),
    Month = month(Date)
  )

# Assign ice sectors (same function as sea ice script)
assign_ice_sector <- function(lon) {
  lon <- ((lon + 180) %% 360) - 180
  case_when(
    lon >= -130 & lon < -70  ~ "Amundsen Bellingshausen",
    lon >= -70  & lon < -15  ~ "Weddell Sea",
    lon >= -15  & lon < 70   ~ "King Haakon VII",
    lon >= 70   & lon < 165  ~ "East Antarctica",
    lon >= 165  | lon < -130 ~ "Ross-Amundsen",
    TRUE ~ NA_character_
  )
}

whales_summer <- whales %>%
  mutate(Ice_Sector = assign_ice_sector(Longitude)) %>%
  filter(!is.na(Ice_Sector), Month %in% c(12, 1, 2)) %>%
  group_by(Year, Ice_Sector) %>%
  summarise(
    mean_encounter_rate = mean(densitykm, na.rm = TRUE),
    .groups = "drop"
  )

# Prepare ice predictors (from sea ice script output)
ice_predictors <- sector_seasonal %>%
  filter(season %in% c("Winter", "Spring")) %>%
  select(season_year, sector, season, mean_anom_km2) %>%
  rename(Year = season_year, Ice_Sector = sector)

whale_ice <- whales_summer %>%
  left_join(ice_predictors, by = c("Year", "Ice_Sector"))

# --- Figure 14: Winter SIE vs summer encounter rate ---
p_winter <- ggplot(
  whale_ice %>% filter(season == "Winter"),
  aes(x = mean_anom_km2, y = mean_encounter_rate)
) +
  geom_point(size = 3, alpha = 0.85) +
  geom_smooth(method = "loess", se = FALSE, linewidth = 0.6) +
  facet_wrap(~ Ice_Sector, scales = "free_y") +
  scale_x_continuous(labels = label_number(scale = 1e-6)) +
  labs(
    x = "Preceding winter SIE anomaly (million km²)",
    y = "Mean summer encounter rate (whales km⁻¹)"
  ) +
  theme_minimal(base_size = 15)

ggsave(
  file.path(fig_dir, "Figure14_Winter_SIE_vs_Summer_Encounter.png"),
  p_winter,
  width = 12, height = 8, dpi = 300, bg = "white"
)

# --- Figure 15: Spring SIE vs summer encounter rate ---
p_spring <- ggplot(
  whale_ice %>% filter(season == "Spring"),
  aes(x = mean_anom_km2, y = mean_encounter_rate)
) +
  geom_point(size = 3, alpha = 0.85) +
  geom_smooth(method = "loess", se = FALSE, linewidth = 0.6) +
  facet_wrap(~ Ice_Sector, scales = "free_y") +
  scale_x_continuous(labels = label_number(scale = 1e-6)) +
  labs(
    x = "Preceding spring SIE anomaly (million km²)",
    y = "Mean summer encounter rate (whales km⁻¹)"
  ) +
  theme_minimal(base_size = 15)

ggsave(
  file.path(fig_dir, "Figure15_Spring_SIE_vs_Summer_Encounter.png"),
  p_spring,
  width = 12, height = 8, dpi = 300, bg = "white"
)

# --- Figure 16: Combined winter–spring SIE vs summer encounter rate ---
ice_pre_summer <- sector_seasonal %>%
  filter(season %in% c("Winter", "Spring")) %>%
  group_by(season_year, sector) %>%
  summarise(
    pre_summer_SIE_anom_km2 = mean(mean_anom_km2, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  rename(Year = season_year, Ice_Sector = sector)

whale_ice_combined <- whales_summer %>%
  left_join(ice_pre_summer, by = c("Year", "Ice_Sector"))

p_combined <- ggplot(
  whale_ice_combined,
  aes(x = pre_summer_SIE_anom_km2, y = mean_encounter_rate)
) +
  geom_point(size = 3, alpha = 0.85) +
  geom_smooth(method = "loess", se = FALSE, linewidth = 0.6) +
  facet_wrap(~ Ice_Sector, scales = "free_y") +
  scale_x_continuous(labels = label_number(scale = 1e-6)) +
  labs(
    x = "Combined winter–spring SIE anomaly (million km²)",
    y = "Mean summer encounter rate (whales km⁻¹)"
  ) +
  theme_minimal(base_size = 15)

ggsave(
  file.path(fig_dir, "Figure16_WinterSpring_SIE_vs_Summer_Encounter.png"),
  p_combined,
  width = 12, height = 8, dpi = 300, bg = "white"
)

# --- Stats used in Results ---
winter_stats <- whale_ice %>%
  filter(season == "Winter") %>%
  group_by(Ice_Sector) %>%
  summarise(
    rho = cor(mean_anom_km2, mean_encounter_rate, method = "spearman", use = "complete.obs"),
    n = sum(!is.na(mean_anom_km2) & !is.na(mean_encounter_rate)),
    .groups = "drop"
  )

spring_stats <- whale_ice %>%
  filter(season == "Spring") %>%
  group_by(Ice_Sector) %>%
  summarise(
    rho = cor(mean_anom_km2, mean_encounter_rate, method = "spearman", use = "complete.obs"),
    n = sum(!is.na(mean_anom_km2) & !is.na(mean_encounter_rate)),
    .groups = "drop"
  )

combined_stats <- whale_ice_combined %>%
  group_by(Ice_Sector) %>%
  summarise(
    rho = cor(pre_summer_SIE_anom_km2, mean_encounter_rate, method = "spearman", use = "complete.obs"),
    n = sum(!is.na(pre_summer_SIE_anom_km2) & !is.na(mean_encounter_rate)),
    .groups = "drop"
  )

winter_stats
spring_stats
combined_stats
