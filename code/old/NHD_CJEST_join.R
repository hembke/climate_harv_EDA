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
#Output: NHD ids with corresponding census tract id


#================DO NOT RERUN Load NHD Data=================
# load matt harv data + nhd lat/long
#load('data/model_est_nhd.RData')

#data %<>% select(Perm_ID, X, Y)

# Check for NAs in X or Y
# sum(is.na(data$X))  # Should be 0
# sum(is.na(data$Y))  # Should be 0
# 
# # Check for non-numeric values (e.g., empty strings)
# sum(data$X == "" | data$Y == "", na.rm = TRUE)


# Remove rows with NA or empty string in X or Y
data_clean <- data %>%
  filter(!is.na(X), !is.na(Y), X != "", Y != "")

# Convert your lake points data frame to an sf object
lake_points <- st_as_sf(data_clean, coords = c("X", "Y"), crs = 4326)

# Read NHD polygons - test data (HUC8)
#nhd <- st_read("data/NHD_test/Shape/NHDWaterbody.shp")

# # read MN NHD data as test
# nhd <- st_read("data/NHD_Minnesota/Shape/NHDWaterbody.shp")
# 
# # subset fcodes of interest
# fcodes.keep = c("39004", "39009", "39010","39011", "39012", "43600")
# sub_nhd = filter(nhd, fcode %in% fcodes.keep)


# load full national NHD - already subset to correct fcodes (done in GIS)
nhd = st_read('data/NHDWaterbody_national/NHD_national.shp')

unique(nhd$fcode)

# remove great lakes,
gl = c("Lake Superior", "Lake Michigan", "Lake Huron", "Lake Ontario", "Lake Michigan")

# load matt data - subset NHD waterbodies that align with harvest data
load("data/model_estimates_for_holly.RData")


harv.wb = unique(model_est$Perm_ID)

# subset nhd by harv waterbodies
nhd.wb = filter(nhd, permanent_ %in% harv.wb)


#TEST
# combine nhd lat long data and model estimates by perm id
#data = left_join(model_est, nhd.c.dd, by="Perm_ID")

nhd.wb = left_join(nhd.wb, model_est, by="Perm_ID")

#================DO NOT RERUN - Load CJEST Data=================
# load CJEST data
tracts <- st_read("data/CJEST_dataverse_files/CJEST-shapefile-codebook/usa/usa.shp")



#===========polygon intersect join==================================

# Ensure your tracts shapefile is read as sf and in the same CRS
tracts <- st_transform(tracts, st_crs(nhd.wb))

# test on subset of data
sub_tracts = filter(tracts, SF == "Maine")
sub_nhd = filter(nhd.wb, State=="Maine")


joined <- st_join(sub_nhd, sub_tracts, join = st_intersects)


#=======================pt-pt join=================================
#subset state of interest
#sub_tracts = filter(tracts, SF == "Minnesota")

# Ensure your tracts shapefile is read as sf and in the same CRS
tracts <- st_transform(tracts, st_crs(lake_points))

# compute tract centroids
tract_centroids <- st_centroid(tracts)

# find nearest tract centroid for each lake point
# Get index of nearest tract centroid for each lake point
nearest_idx <- st_nearest_feature(lake_points, tract_centroids)

# Add tract information to your lake points data
lake_points$nearest_tract_GEOID <- tracts$GEOID[nearest_idx]  # Replace GEOID with your tract ID column

# save combined model estimates and location data as RData
save(lake_points, file='data/nhd_cjest_joined.RData')

#write.csv(lake_points, "data/lake_points.csv", row.names = F)

output <- lake_points %>%
  st_drop_geometry() %>%
  select(Perm_ID, X, Y, nearest_tract_GEOID)


# CJEST census tracts are different IDs to Census Map (Arc data)
test = filter(lake_points, Perm_ID ==120019294)


# START!!
# alternative join - identfy all census tracts a lake falls within


joined <- st_join(fisheries_sf, tracts, join = st_within, left = FALSE)

# Get index of tracts each point falls in
idx <- sf::st_intersects(nhd, tracts)
# For each feature in nhd, idx gives a list of matching tract indices




#================OLD-Calculate Intersections between NHD and Census=================
# INTERSECTIONS - parallel processing
# # Function to parallelize st_intersection
#  parallel_intersection <- function(x, y, n_cores = parallel::detectCores() - 1) {
# #   # Split the first dataset into chunks
#   x_split <- split(x, cut(seq(1, nrow(x)), n_cores))
# 
#   # Process each chunk in parallel
#   results <- pblapply(x_split, function(chunk) {
#     # Make geometries valid before intersection
#     chunk <- st_make_valid(chunk)
#     # Perform intersection with second dataset
#     return(st_intersection(chunk, y))
#   }, cl = n_cores)
# 
#   # Combine results
#   return(do.call(rbind, results))
# }
# # 
# # # Run the parallelized intersection
# intersections <- parallel_intersection(sub_nhd, sub_tracts)


#2. join nhd polygons to census tract polygons - join waterbody to census tract of largest overlap
# Intersect polygons to find overlaps
# intersections <- st_intersection(sub_nhd, sub_tracts)
# 
# # Calculate overlap area for each intersection
# intersections$overlap_area <- st_area(intersections)
# 
# # For each NHD polygon, keep the tract with the largest overlap
# largest_overlap <- intersections %>%
#   group_by(permanent_) %>%  # Replace with your NHD polygon ID field
#   slice_max(order_by = overlap_area, n = 1) %>%
#   ungroup()
# 
# # export data as shapefile
# st_write(largest_overlap, "data/NHD_Census_join.shp")


# spatial join 
joined <- st_join(sub_nhd, sub_tracts, join = st_overlaps, left = FALSE)

# Select only the IDs you want to keep (e.g., Perm_ID from fisheries, GEOID from tracts)
linked_ids <- joined %>%
  st_drop_geometry() %>%
  select(permanent_, GEOID10)   # Add/replace with your actual tract ID column name

tmp.j = filter(joined, GEOID10 == 270955970200)

# Basic plot of points
test=ggplot(data = joined) +
  #geom_point(aes(color=permanent_))+
  geom_sf(aes(color = GEOID10)) +  # Example: color by State, size by Harvest_k
  theme_minimal()+
  theme(legend.position ="none")


ggsave('test.png')



#===============OLD-Join nhd_census with harvest===================

# Join nhd_census locations with harvest data - plot and test
nhd.c <- st_read("data/NHD_Census_join.shp")
nhd.c %<>% rename("Perm_ID" = "prmnnt_")

# join NHD-census data with lat-long of NHD
dd = read.csv('data/NHDWaterbody_fcodes_coordsDD.csv')
dd %<>% rename("Perm_ID" = "permanent_identifier")

nhd.c.dd = left_join(nhd.c, dd, by="Perm_ID")

# load matt harv data 
load("data/model_estimates_for_holly.RData")


#TEST
# combine nhd lat long data and model estimates by perm id
data = left_join(model_est, nhd.c.dd, by="Perm_ID")

# subset waterbodies that have CJEST data (test)
sub = filter(data, !is.na(GEOID10))

#===============================
load('data/nhd_cjest_joined.Rdata')

lake_points$harv_kg_km2 = lake_points$Harvest_kg/lake_points$Area_sqkm



# plot waterbody locations, color by CJEST data


# Basic plot of points
test=ggplot(data = lake_points) +
  #geom_point(aes(color=permanent_))+
  geom_sf(aes(size = harv_kg_km2, color= nearest_tract_GEOID)) +  # Example: color by State, size by Harvest_k
  theme_minimal()+
  theme(legend.position ="none")


ggsave('figures/test2.png')


# visualize model estimates across maine
maine <- map_data("state") %>% dplyr::filter(region == "maine")

# Assuming 'sub' contains points with columns X and Y within Maine
gg = ggplot()
gg = gg + geom_map(data=maine, map=maine,
                   aes(x=long, y=lat, map_id=region),
                   fill="#ffffff", color="#7f7f7f")
gg = gg + geom_point(data=sub,
                     aes(x=X, y=Y, size=N_CLT, color=Harvest_kg),
                     alpha=1/10)
gg = gg + coord_map("albers", lat0=39, lat1=45)
gg = gg + theme_map()
gg


# Full US====================================
# visualize model estimates across us

us <- map_data("state")
us <- fortify(us, region="region")

gg = ggplot()
gg=gg+ geom_map(data=us, map=us,
                aes(x=long, y=lat, map_id=region),
                fill="#ffffff", color="#7f7f7f")
gg <- gg + geom_point(data=sub,
                      aes(x=X, y=Y, color=N_CLT, size=Harvest_kg),
                      alpha=1/10)
gg <- gg + coord_map("albers", lat0=39, lat1=45)
gg <- gg + theme_map()
gg


  
  


joined <- st_join(fisheries_sf, tracts, join = st_within, left = FALSE)



