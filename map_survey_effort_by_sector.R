# Load libraries
library(dplyr)
library(ggplot2)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(readr)

# File paths
data_path <- "data/processed/dens_complete_with_dates.csv"
output_dir <- "figures/maps"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Read data
whale_data <- read_csv(data_path)

cat("Rows:", nrow(whale_data), "\n")

# Standardise density column name
if ("densitykm" %in% names(whale_data)) {
  whale_data <- whale_data %>% rename(density = densitykm)
}

stopifnot("density" %in% names(whale_data))

# Assign Antarctic sea ice sectors (Raphael & Hobbs, 2014)
whale_data <- whale_data %>%
  mutate(
    Sector = case_when(
      Longitude >= -60  & Longitude <   0   ~ "Weddell Sea",
      Longitude >=   0  & Longitude <  70   ~ "King Haakon VII",
      Longitude >=  70  & Longitude < 130   ~ "East Antarctica",
      Longitude >= 130 | Longitude < -130   ~ "Ross Sea",
      Longitude >= -130 & Longitude < -60   ~ "Amundsen & Bellingshausen Seas",
      TRUE ~ NA_character_
    )
  )

table(whale_data$Sector, useNA = "ifany")

# Set up spatial objects
antarctic_crs <- st_crs("+proj=laea +lat_0=-90 +lon_0=0 +datum=WGS84 +units=m +no_defs")

world <- ne_countries(scale = "medium", returnclass = "sf") %>%
  st_transform(crs = antarctic_crs)

whale_sf <- whale_data %>%
  st_as_sf(coords = c("Longitude", "Latitude"), crs = 4326) %>%
  st_transform(crs = antarctic_crs)

# Sector colour scheme
sector_colors <- c(
  "Weddell Sea" = "#E06A9C",
  "King Haakon VII" = "#00C878",
  "East Antarctica" = "#FFD700",
  "Ross Sea" = "#00BFFF",
  "Amundsen & Bellingshausen Seas" = "#8B4513"
)

# Overall survey effort map (Figure 4)
map_effort_overall <- ggplot() +
  geom_sf(data = world, fill = "grey80", color = "black", size = 0.3) +
  geom_sf(
    data = whale_sf,
    aes(color = Sector, size = density, alpha = density),
    shape = 16
  ) +
  coord_sf(
    xlim = c(-3500000, 3500000),
    ylim = c(-3500000, 3500000),
    expand = FALSE
  ) +
  scale_color_manual(values = sector_colors, na.value = "grey50") +
  scale_size_continuous(range = c(1, 5), name = "Survey effort (km)") +
  scale_alpha_continuous(range = c(0.3, 1), name = "Survey effort (km)") +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid = element_line(color = "grey90")
  ) +
  guides(alpha = "none")

ggsave(
  file.path(output_dir, "Figure_survey_effort_by_sector.png"),
  map_effort_overall,
  width = 12,
  height = 10,
  dpi = 300,
  bg = "white"
)
