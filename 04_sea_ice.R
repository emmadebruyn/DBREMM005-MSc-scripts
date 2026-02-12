library(ncdf4)
library(dplyr)
library(lubridate)
library(tidyr)
library(ggplot2)
library(scales)
library(purrr)

cell_area_km2 <- 25 * 25  # 625 km^2 per grid cell

data_path <- "C:/Users/emmak/OneDrive - University of Cape Town/UCT WORK/mini-dissertation/data/for R/sea ice/nsidcG02202v4shmday_monthly_sic.nc"
fig_dir <- "figures/sea_ice"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

nc <- nc_open(data_path)
sic  <- ncvar_get(nc, "cdr_seaice_conc_monthly")
time <- ncvar_get(nc, "time")
lon  <- ncvar_get(nc, "xgrid")
nc_close(nc)

sic[sic < 0 | sic > 1] <- NA

dates <- as.Date(as.POSIXct(time, origin = "1970-01-01", tz = "UTC"))
lon <- ((lon + 180) %% 360) - 180

assign_ice_sector <- function(lon) {
  case_when(
    lon >= -130 & lon < -70  ~ "Amundsen Bellingshausen",
    lon >= -70  & lon < -15  ~ "Weddell Sea",
    lon >= -15  & lon < 70   ~ "King Haakon VII",
    lon >= 70   & lon < 165  ~ "East Antarctica",
    lon >= 165  | lon < -130 ~ "Ross-Amundsen",
    TRUE ~ NA_character_
  )
}

sector_lon <- assign_ice_sector(lon)

ice_mask <- sic >= 0.15

sector_extent <- map_dfr(seq_len(dim(ice_mask)[3]), function(t) {
  ice_slice <- ice_mask[, , t]
  
  tibble(
    year  = year(dates[t]),
    month = month(dates[t]),
    sector = unique(sector_lon)
  ) %>%
    filter(!is.na(sector)) %>%
    rowwise() %>%
    mutate(
      SIE_km2 = sum(ice_slice[, sector_lon == sector], na.rm = TRUE) * cell_area_km2
    ) %>%
    ungroup()
})

sector_extent_anom <- sector_extent %>%
  group_by(sector, month) %>%
  mutate(
    clim_km2    = mean(SIE_km2, na.rm = TRUE),
    anomaly_km2 = SIE_km2 - clim_km2
  ) %>%
  ungroup()

sector_seasonal <- sector_extent_anom %>%
  mutate(
    season = case_when(
      month %in% c(12, 1, 2)  ~ "Summer",
      month %in% c(3, 4, 5)   ~ "Autumn",
      month %in% c(6, 7, 8)   ~ "Winter",
      month %in% c(9, 10, 11) ~ "Spring"
    ),
    season_year = ifelse(month == 12, year + 1, year)
  ) %>%
  filter(season_year >= 1980, season_year <= 2010) %>%
  group_by(season_year, sector, season) %>%
  summarise(mean_anom_km2 = mean(anomaly_km2, na.rm = TRUE), .groups = "drop")

sector_seasonal <- sector_seasonal %>%
  mutate(
    sector_label = recode(
      sector,
      "Amundsen Bellingshausen" = "Amundsen\nBellingshausen",
      "King Haakon VII" = "King Haakon\nVII",
      "East Antarctica" = "East\nAntarctica",
      "Ross-Amundsen" = "Ross–\nAmundsen",
      "Weddell Sea" = "Weddell\nSea"
    )
  )

# Figure 12
fig12 <- ggplot(sector_seasonal, aes(x = season_year, y = mean_anom_km2)) +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.5) +
  geom_line(colour = "steelblue", linewidth = 1.0) +
  facet_grid(season ~ sector_label, scales = "free_y") +
  scale_y_continuous(labels = label_number(scale = 1e-6)) +
  labs(x = "Year", y = "Sea ice extent anomaly (million km²)") +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.x = element_text(size = 13, angle = 90, vjust = 0.5, hjust = 1),
    axis.text.y = element_text(size = 13),
    axis.title = element_text(size = 16),
    strip.text = element_text(size = 16, face = "bold")
  )

ggsave(
  file.path(fig_dir, "Figure12_SIE_anomalies_timeseries.png"),
  fig12,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "white"
)

# Figure 13
fig13 <- ggplot(sector_seasonal, aes(x = season_year, y = season, fill = mean_anom_km2)) +
  geom_tile(color = "white", linewidth = 0.3) +
  facet_wrap(~ sector_label, ncol = 1) +
  scale_fill_gradient2(
    low = "#2C7FB8",
    mid = "white",
    high = "#D7301F",
    midpoint = 0,
    limits = c(-0.5e6, 0.5e6),
    oob = squish,
    labels = label_number(scale = 1e-6),
    name = "SIE anomaly\n(million km²)"
  ) +
  labs(x = "Year", y = "Season") +
  theme_minimal(base_size = 15) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(size = 13, angle = 90, vjust = 0.5, hjust = 1),
    axis.text.y = element_text(size = 13),
    axis.title = element_text(size = 15),
    strip.text = element_text(size = 17, face = "bold"),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 13)
  )

ggsave(
  file.path(fig_dir, "Figure13_SIE_anomalies_heatmap.png"),
  fig13,
  width = 10,
  height = 8,
  dpi = 300,
  bg = "white"
)

# Stats for Results section
sie_variability <- sector_seasonal %>%
  group_by(sector, season) %>%
  summarise(
    sd_anom   = sd(mean_anom_km2, na.rm = TRUE),
    iqr_anom  = IQR(mean_anom_km2, na.rm = TRUE),
    min_anom  = min(mean_anom_km2, na.rm = TRUE),
    max_anom  = max(mean_anom_km2, na.rm = TRUE),
    n_years   = n(),
    .groups = "drop"
  )

sie_variability

kw_season_var <- kruskal.test(sd_anom ~ season, data = sie_variability)
kw_season_var

winter_variability <- sector_seasonal %>%
  filter(season == "Winter") %>%
  group_by(sector) %>%
  summarise(
    sd_winter = sd(mean_anom_km2, na.rm = TRUE),
    min_winter = min(mean_anom_km2, na.rm = TRUE),
    max_winter = max(mean_anom_km2, na.rm = TRUE),
    .groups = "drop"
  )

winter_variability
