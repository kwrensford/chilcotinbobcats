#Detection Rate Corrected for Effort

library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(ggplot2)
library(camtrapR)
library(lubridate)

#Read in camera detections
all_detections <-read.csv("~/chilcotin_bobcats/data/kwasi.bobcats.etc.csv")

#Read in environmental covariates
site_covars <- read.csv("~/chilcotin_bobcats/data/env.vars.2021.csv")

#Load in climate data
climate_files <- list.files("~/chilcotin_bobcats/data/climate_data", pattern = "csv$", full.names = TRUE)

climate_covars <- lapply(climate_files, read.csv)

names(climate_covars) <- c("climatecovars_2018",
                           "climatecovars_2019",
                           "climatecovars_2020",
                           "climatecovars_2021",
                           "climatecovars_2022",
                           "climatecovars_2023",
                           "climatecovars_2024",
                           "climatecovars_2025")

files <- list.files("~/chilcotin_bobcats/data/deployment_data", pattern = "csv$", full.names = TRUE)

deploy_list <- lapply(files, read.csv)

names(deploy_list) <- gsub("\\D", "", basename(files))

#Format date/time

all_detections$date.time <- parse_date_time(
  all_detections$date.time,
  orders = c("mdy HMS", "mdy HM", "mdy"),
  tz = "Canada/Pacific"
)

#Clean station names
clean_station <- function(x) {
  # 1. If underscore exists, keep prefix before underscore
  x <- sub("_.*$", "", x)
  
  # 2. Remove trailing letters after digits (I9off → I9)
  x <- sub("([A-Z]+\\d+).*", "\\1", x)
  
  x
}

results <- results %>%
  mutate(station_clean = clean_station(station))

deploy_all <- results

#Compute numeric deployment days

deploy_all <- deploy_all %>%
  mutate(
    start = ymd(start_date),
    end   = ymd(end_date),
    effort_days = as.numeric(end - start) + 1
  )

effort <- deploy_all %>%
  group_by(station_clean, year) %>%
  summarise(camera_days = sum(effort_days), .groups = "drop")

effort$year <- as.integer(effort$year)

#Species per site per year
det_summary <- all_detections %>%
  group_by(station, year, species) %>%
  summarise(detections = n(), .groups = "drop")

det_summary <- det_summary %>%
  mutate(station_clean = clean_station(station))

#Join detections and effort
rates <- det_summary %>%
  left_join(effort, by = c("station_clean", "year")) %>%
  mutate(rate_per_100 = 100 * detections / camera_days)

#VIsualize effort corrected detections
ggplot(rates, aes(x = year, y = rate_per_100, color = species)) +
  stat_summary(fun = mean, geom = "line", linewidth = 1.2) +
  stat_summary(fun = mean, geom = "point", size = 2) +
  theme_minimal(base_size = 14) +
  labs(
    title = "Effort‑corrected detection rates across years",
    y = "Detections per 100 camera‑days",
    x = "Year"
  )

#Visualized by site
ggplot(rates, aes(station_clean, rate_per_100, fill = species)) +
  geom_col(position = "dodge") +
  theme_minimal(base_size = 14) +
  labs(
    title = "Effort‑corrected detection rates by station",
    y = "Detections per 100 camera‑days",
    x = "Station"
  ) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

#Effort detection per species per year
species_year_effort <- rates %>%
  group_by(species, year) %>%
  summarise(
    effort_corrected = mean(rate_per_100, na.rm = TRUE),
    .groups = "drop"
  )

species_year_effort <- species_year_effort %>%
  mutate(year = factor(year, levels = 2017:2025)) %>%
  filter(!is.na(year))

library(ggplot2)

ggplot(species_year_effort, aes(x = year, y = effort_corrected, fill = species)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ species, scales = "free_y") +
  theme_minimal(base_size = 14) +
  labs(
    title = "Effort‑Corrected Detections per Species per Year",
    x = "Year",
    y = "Detections per 100 Camera‑Days"
  )

#Effort detection per site

##Convert to sf objects
sites_sf <- site_covars %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326)

sites_rates <- sites_sf %>%
  left_join(rates, by = c("station" = "station_clean"))

# get bounding box of your camera sites
bb <- st_bbox(sites_sf)

# download OSM tiles
osm_tiles <- get_tiles(bb, provider = "OpenStreetMap", zoom = 10)

ggplot() +
  layer_spatial(osm_tiles) +
  geom_sf(data = sites_rates, size = 2, color = "black") +
  geom_sf(data = filter(sites_det, species == "bobcat"),
          aes(color = n, size = n)) +
  scale_color_viridis_c() +
  coord_sf() +
  labs(title = "Bobcat detections with OSM basemap")

ggplot() +
  layer_spatial(osm_tiles) +
  geom_sf(data = sites_sf, size = 2, color = "black") +
  geom_sf(data = filter(sites_det, species == "canada lynx"),
          aes(color = n, size = n)) +
  scale_color_viridis_c() +
  coord_sf() +
  labs(title = "Lynx detections with OSM basemap")

ggplot() +
  layer_spatial(osm_tiles) +
  geom_sf(data = sites_sf, size = 2, color = "black") +
  geom_sf(data = filter(sites_det, species == "snowshoe hare"),
          aes(color = n, size = n)) +
  scale_color_viridis_c() +
  coord_sf() +
  labs(title = "Snowshoe hare detections with OSM basemap")

#Naive Occupancy

rates_pa <- rates %>%
  mutate(pa = detections > 0)

naive_occ <- rates_pa %>%
  group_by(species, year) %>%
  summarise(
    n_sites = n(),
    n_occupied = sum(pa),
    naive_occupancy = n_occupied / n_sites,
    .groups = "drop"
  )

occ_site_year <- rates_pa %>%
  group_by(species, station_clean, year) %>%
  summarise(pa = any(pa), .groups = "drop")

ggplot(occ_site_year, aes(year, station_clean, fill = pa)) +
  geom_tile() +
  facet_wrap(~ species) +
  scale_fill_manual(values = c("white", "steelblue")) +
  theme_minimal(base_size = 12) +
  labs(
    title = "Site-level naive occupancy",
    x = "Year",
    y = "Station"
  )

stations <- unique(effort$station_clean)
years <- unique(effort$year)
species <- unique(det$species)

full_grid <- expand.grid(
  station_clean = stations,
  year = years,
  species = species,
  stringsAsFactors = FALSE
)

