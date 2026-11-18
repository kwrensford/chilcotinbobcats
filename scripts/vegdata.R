#Vegetation Data Download

library(tidyverse)
library(MODISTools)

#Format locations for MODIS
cam_locations <- climate_site_covars %>%
  select(-ends_with(".y")) %>%
  rename(site_name = ID1, lat = lat.x) %>%
  select(site_name, lat, long) %>%
  distinct(site_name, .keep_all = TRUE)

mt_products()

evi <- mt_batch_subset(
  df = cam_locations,
  product = "MOD13Q1",
  band = "250m_16_days_EVI",
  start = "2018-01-01",
  end = "12-31-2025"
)
