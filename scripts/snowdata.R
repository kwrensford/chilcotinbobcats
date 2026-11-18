#Snow Data Download
Sys.setenv(CURL_SSL_BACKEND = "schannel")

library(tidyverse)
library(MODISTools)
library(httr)
library(curl)
library(remotes)

remotes::install_github("marinosr/SNODASR")

library(SNODASR)

# Disable SSL verification globally for curl/httr in this R session
set_config(config(ssl_verifypeer = 0L, ssl_verifyhost = 0L))

#Load in camera locations

#Format locations for MODIS
cam_locations <- climate_site_covars %>%
  select(-ends_with(".y")) %>%
  rename(site_name = ID1, lat = lat.x) %>%
  select(site_name, lat, long) %>%
  distinct(site_name, .keep_all = TRUE)
  
snow_data <- download.SNODAS(
  dates = ,
  [atj = "data/SNODAStest"]
)