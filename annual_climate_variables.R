#Annual Climate and Phenology Variables

library(dplyr)
library(tidyr)
library(ggplot2)
library(ClimateNAr)
library(data.table)

#Dowload climate data for all camera locations
climate_years <- c("Year_2018.ann",
                   "Year_2019.ann", 
                   "Year_2020.ann", 
                   "Year_2021.ann", 
                   "Year_2022.ann",
                   "Year_2023.ann",
                   "Year_2024.ann",
                   "Year_2025.ann")


climate_list <- lapply(climate_years, function(yr){
  ClimateNA_API2(
    ClimateBC_NA = "NA",
    inputFile = "data/cam_locations.csv",
    period = yr,
    MSY = "MSY"
  )
})
  

ClimateNA_API2(
  ClimateBC_NA = "NA",
  inputFile = "data/cam_locations.csv",
  period = climate_years[4],
  MSY = "SY"
)

ClimateNA_API2(
  ClimateBC_NA = "NA",
  inputFile = "data/cam_locations.csv",
  period = climate_years[5],
  MSY = "SY"
)

ClimateNA_API2(
  ClimateBC_NA = "NA",
  inputFile = "data/cam_locations.csv",
  period = climate_years[6],
  MSY = "SY"
)

ClimateNA_API2(
  ClimateBC_NA = "NA",
  inputFile = "data/cam_locations.csv",
  period = climate_years[7],
  MSY = "SY"
)

ClimateNA_API2(
  ClimateBC_NA = "NA",
  inputFile = "data/cam_locations.csv",
  period = climate_years[8],
  MSY = "SY"
)

climate_2018 <- read.csv("data/cam_locations_Year_2018.annMSY")
