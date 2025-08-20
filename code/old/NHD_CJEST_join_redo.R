## Clear workspace and console
rm(list=ls()); cat("\014")

# Load required packages
library(plyr); library(dplyr); library(magrittr); library(ggplot2)
library(lubridate); library(tidyr); library(scales); library(gridExtra)
library(tidyverse)
library(patchwork)
library(ggpattern)
library(sp)
library(sf)
library(measurements)
library(mapproj)
library(maps)
library(ggthemes)



# This code loads NHD data, subsets to fcodes of interest, then joins to CJEST census-tract data
#Output: NHD ids with all corresponding census tract id
#==========================================================

# load matt data to subset waterbodies with harvest data
load('data/model_est_nhd.RData')

# Check for NAs in X or Y
sum(is.na(data$X))  # Should be 0
sum(is.na(data$Y))  # Should be 0

# Remove rows with NA or empty string in X or Y
data_clean <- data %>%
  filter(!is.na(X), !is.na(Y), X != "", Y != "")

# Convert your lake points data frame to an sf object
lake_points <- st_as_sf(data_clean, coords = c("X", "Y"), crs = 4326)

# load CJEST data 
tracts <- st_read("data/CJEST_dataverse_files/CJEST-shapefile-codebook/usa/usa.shp") %>% 
  st_make_valid()

# extract tract ids and geometry (all that's needed for join)
tracts %<>% select("GEOID10","geometry")

# Ensure your tracts shapefile is read as sf and in the same CRS
lake_points <- st_transform(lake_points, st_crs(tracts))

#Spatial join: assign each centroid to the containing tract
joined <- st_join(lake_points, tracts, join = st_within, left = FALSE)

#Extract just the IDs you want
result <- joined %>%
  st_drop_geometry() %>%
  select(Perm_ID), GEOID10)  # replace with your actual column names

# Save as CSV
write.csv(result, "centroid_to_tract.csv", row.names = FALSE)




# Identify tracts touching any lake (strict boundary contact)
touching_tracts <- tracts %>% 
  st_filter(lakes, .predicate = st_touches)







