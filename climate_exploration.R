#Climate variation exploration
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(ggplot2)
library(camtrapR)
library(ggfortify)
library(ggrepel)
library(forcats)
library(lubridate)
library(unmarked)
library(camtrapR)
library(overlap)
library(ggmap)
library(reshape2)
library(corrplot)
library(terra)
library(mapview)
library(sf)
library(exactextractr)
library(xml2)
library(geodata)
library(viridis)
library(scales)
library(colorspace)
library(spOccupancy)
library(ClimateNAr)
library(ubms)
library(data.table)
library(purrr)
library(ISOweek)
library(ggspatial)
library(maptiles)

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

#Snow variation across sites

ggplot(climate_panel, aes(x = station, y = PAS, color = factor(year))) +
  geom_point(alpha = 0.6) +
  theme_bw() +
  theme(axis.text.x = element_blank()) +
  labs(y = "PAS", color = "Year")

ggplot(climate_panel, aes(x = year, y = PAS, group = station, color = station)) +
  geom_line(alpha = 0.5) +
  theme_bw()

clim_long <- climate_panel %>%
  pivot_longer(cols = c(PAS, MAT, MAP),
               names_to = "variable",
               values_to = "value")

ggplot(clim_long, aes(x = year, y = value, color = variable)) +
  geom_line(alpha = 0.7) +
  facet_wrap(~ station, scales = "free_y") +
  theme_bw()
