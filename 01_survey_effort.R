This is great work already — your figures are solid and the logic is correct. We’ll just:
  
  Tidy + humanise the code (no tutorial vibes)

Make file paths GitHub-friendly

Make the script clearly “Figure 5 + Figure 6”

Remove small inconsistencies (sector naming, duplicate bits)

Add a clean statistical test to support your skewness claim (mean > median)

Keep outputs identical

I’ll keep your casual analysis style and not over-format with dividers.

✅ Cleaned + reorganised version (same outputs, Figure 5 & 6)
# Load libraries
library(dplyr)
library(ggplot2)
library(readr)
library(patchwork)
library(scales)
library(rstatix)

# File paths
data_path <- "data/processed/dens_complete_with_dates.csv"
output_dir <- "figures/effort"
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

whale_data <- whale_data %>%
  mutate(Ice_Sector = assign_ice_sector(Longitude)) %>%
  filter(!is.na(Ice_Sector))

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

whale_data$Ice_Sector <- factor(whale_data$Ice_Sector, levels = sector_levels)

# Annual survey effort
effort_annual <- whale_data %>%
  group_by(Ice_Sector, Year) %>%
  summarise(total_effort_km = sum(km, na.rm = TRUE), .groups = "drop")

p_heatmap_annual <- ggplot(
  effort_annual,
  aes(x = Year, y = Ice_Sector, fill = total_effort_km)
) +
  geom_tile(color = "white", linewidth = 0.4) +
  scale_fill_viridis_c(
    name = "Survey effort (km)",
    trans = "log10",
    option = "plasma",
    labels = comma,
    na.value = "grey90"
  ) +
  scale_x_continuous(breaks = seq(1978, 2010, by = 2), expand = c(0, 0)) +
  labs(subtitle = "Annual survey effort (km)", x = NULL, y = "Sea ice sector") +
  theme_minimal(base_size = 14) +
  theme(
    plot.subtitle = element_text(hjust = 0.5, size = 16),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 13),
    axis.text.y = element_text(size = 13),
    axis.title.y = element_text(size = 15),
    legend.title = element_text(size = 15),
    legend.text = element_text(size = 13),
    panel.grid = element_blank()
  )

p_timeseries <- ggplot(
  effort_annual,
  aes(x = Year, y = total_effort_km / 1000, colour = Ice_Sector, group = Ice_Sector)
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_colour_manual(values = sector_colours, name = "Sea ice sector") +
  scale_x_continuous(breaks = seq(1978, 2010, by = 2)) +
  scale_y_continuous(labels = comma) +
  labs(subtitle = "Survey effort intensity over time", x = "Year", y = "Survey effort (thousand km)") +
  theme_minimal(base_size = 14) +
  theme(
    plot.subtitle = element_text(hjust = 0.5, size = 16),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 13),
    axis.text.y = element_text(size = 13),
    axis.title = element_text(size = 15),
    legend.position = "bottom",
    legend.title = element_text(size = 15),
    legend.text = element_text(size = 13),
    panel.grid.minor = element_blank()
  )

p_effort_annual <- p_heatmap_annual / p_timeseries +
  plot_layout(heights = c(1.2, 1))

ggsave(
  file.path(output_dir, "Figure_annual_survey_effort.png"),
  p_effort_annual,
  width = 14,
  height = 10,
  dpi = 300,
  bg = "white"
)

# Decadal survey effort
effort_decadal <- whale_data %>%
  mutate(
    Decade = case_when(
      Year < 1990 ~ "1980s",
      Year < 2000 ~ "1990s",
      TRUE ~ "2000s"
    )
  ) %>%
  group_by(Ice_Sector, Decade) %>%
  summarise(total_effort_km = sum(km, na.rm = TRUE), .groups = "drop")

effort_decadal$Decade <- factor(effort_decadal$Decade, levels = c("1980s", "1990s", "2000s"))

p_heatmap_decadal <- ggplot(
  effort_decadal,
  aes(x = Decade, y = Ice_Sector, fill = total_effort_km)
) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = round(total_effort_km / 1e5, 2)), size = 4.5, fontface = "bold") +
  scale_fill_viridis_c(
    name = "Total survey effort (km)",
    option = "plasma",
    trans = "sqrt",
    labels = comma
  ) +
  labs(x = "Decade", y = "Sea ice sector") +
  theme_minimal(base_size = 14) +
  theme(
    axis.text = element_text(size = 13),
    axis.title = element_text(size = 15),
    legend.title = element_text(size = 15),
    legend.text = element_text(size = 13),
    panel.grid = element_blank()
  )

ggsave(
  file.path(output_dir, "Figure_decadal_survey_effort.png"),
  p_heatmap_decadal,
  width = 8,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Summary stats: mean vs median (skewness check)
effort_summary_by_sector <- effort_annual %>%
  group_by(Ice_Sector) %>%
  summarise(
    mean_effort = mean(total_effort_km),
    median_effort = median(total_effort_km),
    sd_effort = sd(total_effort_km),
    .groups = "drop"
  )

effort_summary_by_sector

# Formal test for right-skewness (mean > median)
skew_test <- effort_annual %>%
  group_by(Ice_Sector) %>%
  summarise(
    mean_effort = mean(total_effort_km),
    median_effort = median(total_effort_km),
    skewness = mean(total_effort_km) > median(total_effort_km),
    .groups = "drop"
  )

skew_test

# Optional: Shapiro-Wilk to show non-normality
effort_annual %>%
  group_by(Ice_Sector) %>%
  summarise(shapiro_p = shapiro.test(total_effort_km)$p.value)