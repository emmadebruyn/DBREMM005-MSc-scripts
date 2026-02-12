# Load libraries
library(dplyr)
library(ggplot2)
library(readr)
library(patchwork)
library(scales)

# File paths
data_path <- "data/processed/dens_complete_with_dates.csv"
output_dir <- "figures/encounter_rate"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# Load data
whale_data <- read_csv(data_path)

# Assign sea ice sectors based on longitude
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

sector_levels <- c(
  "East Antarctica",
  "King Haakon VII",
  "Weddell Sea",
  "Amundsen Bellingshausen",
  "Ross-Amundsen"
)

sector_colours <- c(
  "East Antarctica" = "#FF8C00",
  "King Haakon VII" = "#32CD32",
  "Weddell Sea" = "#4169E1",
  "Amundsen Bellingshausen" = "#9370DB",
  "Ross-Amundsen" = "#DC143C"
)

whale_data <- whale_data %>%
  mutate(Ice_Sector = assign_ice_sector(Longitude)) %>%
  filter(!is.na(Ice_Sector)) %>%
  mutate(Ice_Sector = factor(Ice_Sector, levels = sector_levels))

# Annual encounter rates
encounter_annual <- whale_data %>%
  group_by(Ice_Sector, Year) %>%
  summarise(
    mean_encounter_rate = mean(densitykm, na.rm = TRUE),
    .groups = "drop"
  )

# Common colour scale
er_fill_scale <- scale_fill_viridis_c(
  name = "Mean encounter rate\n(whales km⁻¹)",
  option = "plasma",
  begin = 0.1,
  end = 0.95,
  limits = c(0, 0.08),
  oob = scales::squish,
  labels = scales::number_format(accuracy = 0.01)
)

# Figure 10: annual heatmap
p_er_heatmap <- ggplot(
  encounter_annual,
  aes(x = Year, y = Ice_Sector, fill = mean_encounter_rate)
) +
  geom_tile(color = "white", linewidth = 0.4) +
  er_fill_scale +
  scale_x_continuous(breaks = seq(1978, 2010, by = 2), expand = c(0, 0)) +
  labs(x = NULL, y = "Sea ice sector") +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12),
    panel.grid = element_blank()
  )

# Figure 10: annual time series
p_er_timeseries <- ggplot(
  encounter_annual,
  aes(x = Year, y = mean_encounter_rate, colour = Ice_Sector, group = Ice_Sector)
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = sector_colours, name = "Sea ice sector") +
  scale_x_continuous(breaks = seq(1978, 2010, by = 2)) +
  scale_y_continuous(labels = comma) +
  labs(x = "Year", y = "Mean encounter rate (whales km⁻¹)") +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    legend.position = "bottom",
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12),
    panel.grid.minor = element_blank()
  )

p_encounter_annual <- p_er_heatmap / p_er_timeseries +
  plot_layout(heights = c(1.2, 1))

ggsave(
  file.path(output_dir, "Figure_annual_encounter_rates.png"),
  p_encounter_annual,
  width = 14,
  height = 10,
  dpi = 300,
  bg = "white"
)

# Decadal encounter rates
encounter_decadal <- whale_data %>%
  mutate(
    Decade = case_when(
      Year < 1990 ~ "1980s",
      Year < 2000 ~ "1990s",
      TRUE        ~ "2000s"
    )
  ) %>%
  group_by(Ice_Sector, Decade) %>%
  summarise(
    mean_encounter_rate = mean(densitykm, na.rm = TRUE),
    .groups = "drop"
  )

encounter_decadal$Decade <- factor(encounter_decadal$Decade, levels = c("1980s", "1990s", "2000s"))

# Figure 11: decadal heatmap
p_er_decadal <- ggplot(
  encounter_decadal,
  aes(x = Decade, y = Ice_Sector, fill = mean_encounter_rate)
) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = round(mean_encounter_rate, 2)), size = 4, fontface = "bold") +
  er_fill_scale +
  labs(x = "Decade", y = "Sea ice sector") +
  theme_minimal(base_size = 14) +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12),
    panel.grid = element_blank()
  )

ggsave(
  file.path(output_dir, "Figure_decadal_encounter_rates.png"),
  p_er_decadal,
  width = 8,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Stats
encounter_sector_stats <- encounter_annual %>%
  group_by(Ice_Sector) %>%
  summarise(
    mean_encounter = mean(mean_encounter_rate, na.rm = TRUE),
    median_encounter = median(mean_encounter_rate, na.rm = TRUE),
    min_encounter = min(mean_encounter_rate, na.rm = TRUE),
    max_encounter = max(mean_encounter_rate, na.rm = TRUE),
    n_years = n(),
    .groups = "drop"
  )

encounter_sector_stats

kruskal.test(mean_encounter_rate ~ Ice_Sector, data = encounter_annual)

pairwise.wilcox.test(
  encounter_annual$mean_encounter_rate,
  encounter_annual$Ice_Sector,
  p.adjust.method = "BH"
)

kruskal.test(mean_encounter_rate ~ Decade, data = encounter_decadal)
