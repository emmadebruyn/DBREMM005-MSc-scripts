library(dplyr)
library(ggplot2)
library(readr)
library(scales)

setwd("C:/Users/emmak/OneDrive - University of Cape Town/UCT WORK/mini-dissertation/")

data_path <- "C:/Users/emmak/OneDrive - University of Cape Town/UCT WORK/mini-dissertation/data/for R/sector and area analyses/corrected sectors/dens_complete_with_dates.csv"
output_dir <- "figures/sightings"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

df <- read_csv(data_path)

assign_ice_sector <- function(lon) {
  lon <- ((lon + 180) %% 360) - 180
  
  case_when(
    lon >= -130 & lon < -70  ~ "Amundsen-Bellingshausen",
    lon >= -70  & lon < -15  ~ "Weddell Sea",
    lon >= -15  & lon < 70   ~ "King Haakon VII",
    lon >= 70   & lon < 165  ~ "East Antarctica",
    lon >= 165  | lon < -130 ~ "Ross-Amundsen",
    TRUE ~ NA_character_
  )
}

df <- df %>%
  mutate(Ice_Sector = assign_ice_sector(Longitude)) %>%
  filter(!is.na(Ice_Sector))

sector_levels <- c(
  "Ross-Amundsen",
  "Amundsen-Bellingshausen",
  "Weddell Sea",
  "King Haakon VII",
  "East Antarctica"
)

df$Ice_Sector <- factor(df$Ice_Sector, levels = sector_levels)

year_sector <- df %>%
  group_by(Year, Ice_Sector) %>%
  summarise(
    total_sightings = sum(hump, na.rm = TRUE),
    effort_km = sum(km, na.rm = TRUE),
    .groups = "drop"
  )

# Figure 7: heatmap of sightings by year and sector
p_heatmap_sightings <- ggplot(
  year_sector,
  aes(x = Year, y = Ice_Sector, fill = total_sightings)
) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_viridis_c(
    name = "Total whales observed",
    trans = "log10",
    option = "plasma",
    labels = comma,
    na.value = "grey90"
  ) +
  scale_x_continuous(breaks = seq(1978, 2010, by = 2), expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(x = "Year", y = "Sea ice sector") +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12),
    panel.grid = element_blank()
  )

ggsave(
  file.path(output_dir, "Figure7_sightings_heatmap.png"),
  p_heatmap_sightings,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Figure 8: total sightings and effort by year (dual axis)
year_total <- df %>%
  group_by(Year) %>%
  summarise(
    total_sightings = sum(hump, na.rm = TRUE),
    total_effort_km = sum(km, na.rm = TRUE),
    .groups = "drop"
  )

scale_factor <- max(year_total$total_sightings, na.rm = TRUE) /
  max(year_total$total_effort_km, na.rm = TRUE)

p_total_ts <- ggplot(year_total, aes(x = Year)) +
  geom_line(aes(y = total_sightings), linewidth = 1.1) +
  geom_line(aes(y = total_effort_km * scale_factor), linetype = "dashed", linewidth = 1) +
  scale_y_continuous(
    name = "Total humpback whale sightings",
    sec.axis = sec_axis(~ . / scale_factor, name = "Survey effort (km)")
  ) +
  scale_x_continuous(breaks = seq(1978, 2010, by = 2)) +
  labs(x = "Year") +
  theme_minimal(base_size = 14) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(size = 14)
  )

ggsave(
  file.path(output_dir, "Figure8_total_sightings_and_effort_timeseries.png"),
  p_total_ts,
  width = 12,
  height = 6,
  dpi = 300,
  bg = "white"
)

# Figure 9: selected sectors – sightings vs effort over time
selected_sectors <- c("Ross-Amundsen", "King Haakon VII", "East Antarctica")

year_sector_sel <- year_sector %>%
  filter(Ice_Sector %in% selected_sectors)

p_sector_ts <- ggplot(year_sector_sel, aes(x = Year)) +
  geom_line(aes(y = total_sightings, colour = Ice_Sector), linewidth = 1.1) +
  geom_line(
    aes(y = effort_km * scale_factor, colour = Ice_Sector),
    linetype = "dashed",
    linewidth = 1
  ) +
  facet_wrap(~ Ice_Sector, scales = "free_y", ncol = 1) +
  scale_y_continuous(
    name = "Total humpback whale sightings",
    sec.axis = sec_axis(~ . / scale_factor, name = "Survey effort (km)")
  ) +
  scale_x_continuous(breaks = seq(1978, 2010, by = 4)) +
  labs(x = "Year") +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "none"
  )

ggsave(
  file.path(output_dir, "Figure9_sector_timeseries_sightings_vs_effort.png"),
  p_sector_ts,
  width = 10,
  height = 10,
  dpi = 300,
  bg = "white"
)

# Stats: are sightings unevenly distributed among sectors?
sightings_by_sector <- year_sector %>%
  group_by(Ice_Sector) %>%
  summarise(total_sightings = sum(total_sightings), .groups = "drop")

kruskal.test(total_sightings ~ Ice_Sector, data = sightings_by_sector)
kruskal.test(total_sightings ~ Ice_Sector, data = year_sector)
# Correlations between sightings and effort by sector
cor.test(year_sector$total_sightings[year_sector$Ice_Sector == "East Antarctica"],
         year_sector$effort_km[year_sector$Ice_Sector == "East Antarctica"],
         method = "spearman")

cor.test(year_sector$total_sightings[year_sector$Ice_Sector == "King Haakon VII"],
         year_sector$effort_km[year_sector$Ice_Sector == "King Haakon VII"],
         method = "spearman")

cor.test(year_sector$total_sightings[year_sector$Ice_Sector == "Ross-Amundsen"],
         year_sector$effort_km[year_sector$Ice_Sector == "Ross-Amundsen"],
         method = "spearman")

