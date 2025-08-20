## Clear workspace and console
rm(list=ls()); cat("\014")

# Load required packages
library(magrittr)
library(tidyverse) 
library(sp)
library(sf)
library(maps)


# this code joins fish harvest, nhd, and cejst 
# it identifies (T/F) whether a given lake intersects a census tract 
# then binds joined lake-tracts to calculate mean flood and fire risk for a given lake
# output: 2 datasets - 1) joined harvest, climate risk data; 2) summarized risk data for each waterbody


#= SKIP=====BIND NHD REGIONS + HARVEST====================================
# combine regional nhd data
# load all regional nhd datasets
# load("data/raw/nhd_regions/northeast_nhd.RData")
# load("data/raw/nhd_regions/midwest_nhd.RData")
# load("data/raw/nhd_regions/ngp_nhd.RData")
# load("data/raw/nhd_regions/sgp_nhd.RData")
# load("data/raw/nhd_regions/southeast_nhd.RData")
# load("data/raw/nhd_regions/southwest_nhd.RData")
# load("data/raw/nhd_regions/northwest_nhd.RData")
# 
# 
# # create dataframes from lists - bind into single dataset
# nw_df = bind_rows(nw_nhd)
# ne_df = bind_rows(ne_nhd)
# ngp_df = bind_rows(ngp_nhd)
# sw_df = bind_rows(sw_nhd)
# sgp_df = bind_rows(sgp_nhd)
# se_df = bind_rows(se_nhd)
# mw_df = bind_rows(mw_nhd)
# 
# # bind all regions to single dataset
# nhd = bind_rows(nw_df, ne_df, ngp_df, sw_df, sgp_df, se_df, mw_df)
# 
# save(nhd, file= "data/prepped/full_nhd.RData")

#load nhd data - already subset to correct fcodes
# load('data/prepped/full_nhd.RData')
# 
# colnames(nhd)[colnames(nhd) == "perm_id"] = "Perm_ID"
# colnames(nhd)[colnames(nhd) == "state"] = "State"
# colnames(nhd)[colnames(nhd) == "istate"] = "Region"
# 
# reg = nhd %>% select("State", "Region") %>%
#   unique()
# 
# nhd %<>% select(-c(fcode,area))
# 
# # load fish harvest
# load('data/raw/model_estimates_for_holly.RData')
# 
# model_est %<>% select(-Nhd_fcode)
# 
# # join harvest data to nhd - only select lakes with harvest data
# nhd_harv = left_join(model_est, nhd, by=c("Perm_ID", "State"))
# 
# # remove great lakes - lake erie, lake st clair, lake huron, lake superior, lake michigan, lake ontario
# gl.ids = c("156590089", "155396355", "{182CC4F2-BC28-4902-8FAF-1585CA67D246}", "{D93A3048-2CD8-4E81-9E4D-44A949E98BBB}",
#            "{0BB28A37-D665-4735-A2DA-5C08014F9EEF}", "152712037")
# 
# nhd_harv %<>% filter(!(Perm_ID %in% gl.ids))
# 
# save(nhd_harv, file='data/prepped/nhd_harvest.RData')

#====LOAD NHD-HARVEST + CEJST DATA========================================
# load nhd harvest data
load('data/prepped/nhd_harvest.RData')

reg = nhd_harv %>% select("State", "Region") %>%
  unique()

# count total number of states                     
sts = unique(nhd_harv$State)

# count total number of regions                   
rgs = unique(nhd_harv$Region)

# load CEJST dataset
tracts = st_read("data/raw/CJEST_dataverse_files/CJEST-shapefile-codebook/usa/usa.shp")

# select columns of interest
tracts %<>% select("GEOID10","SF", "FLD_PFS","WFR_PFS","geometry")
colnames(tracts)[colnames(tracts) == "SF"] = "State"

tract_sub = tracts

# remove non-CONUS states
tract_sub %<>% filter(State %in% sts)
tract_sub = left_join(tract_sub, reg, by="State")

# Convert nhd harv to sf
lake_sf <- st_as_sf(nhd_harv)

# make sure nhd and tracts are in same crs
tract_sub <- st_transform(tract_sub, st_crs(lake_sf))


#===SKIP==RUN national intersect analysis================================================

# identify which tracts intersect with each lake
all_intersects <- st_intersects(lake_sf, tract_sub) # takes awhile! ()

#save(all_intersects, file='data/prepped/all_intersects.RData') # in case crash

# Build a data.frame mapping waterbodies to tracts
result_list <- lapply(seq_along(all_intersects), function(i) {
  if (length(all_intersects[[i]]) > 0) {
    data.frame(
      waterbody_id = lake_sf$Perm_ID[i],
      tract_id = tract_sub$GEOID10[all_intersects[[i]]]
    )
  } else {
    data.frame(
      waterbody_id = lake_sf$Perm_ID[i],
      tract_id = NA_character_
    )
  }
}) %>% bind_rows()

# save intersect results in case crash
#save(result_list, file='data/prepped/nhd_tracts_ALL_join.RData')


#==evaluate intersections + add waterbody lat long centroids============================

# load overlap data
load('data/prepped/nhd_tracts_ALL_join.RData')

# check NAs
sum(is.na(result_list$tract_id)) #34883 waterbodies missing tracts - all fall in canada - remove from dataset and join 

# remove NA ids
all_joins = result_list %>% 
  filter(!is.na(tract_id))

sum(is.na(all_joins$tract_id))


all_joins %<>% dplyr::rename(Perm_ID = waterbody_id, 
                             GEOID10 = tract_id)

# join overlaps with harvest and risk data
data = all_joins

# remove geometries from nhd_harv and tracts for joins 
tract_df = tract_sub %>% st_drop_geometry()
nhd_harv_df = nhd_harv %>% select(-c("geometry", "fcode","Nhd_fcode", "area"))

# join tract-wb joins to tract data to summarize
data = left_join(data, tract_df, by=c("GEOID10"))

# remove tracts without flood or fire data
data %<>% filter(!is.na(FLD_PFS))

data_sum = data %>% group_by(Region, State, Perm_ID) %>%
  summarize(fl_mn = mean(FLD_PFS),
            fr_mn = mean(WFR_PFS),
            n.tracts = n(), .groups="drop")

# want to calculate centroid lat long of lake waterbodies and add to dataset
wb_id_join = unique(data_sum$Perm_ID)

# subset nhd_harv by those with census data 
nhd_join = filter(nhd_harv, Perm_ID %in% wb_id_join)

# Convert nhd harv to sf
nhd_join <- st_as_sf(nhd_join)

# calculate centroids
centroids <- nhd_join
coords <- st_centroid(centroids) # calculate centroids

coord2 = st_coordinates(coords) # extract lat long of centroids

# save lat and long as columns
nhd_join$longitude <- coord2[,1]
nhd_join$latitude  <- coord2[,2]

# combine lat long and harv with full dataset
nhd_harv_jn = nhd_join %>%
  select("Region", "State", "Perm_ID","Effort_hrs","Catch_num","Harvest_kg", "longitude","latitude") %>%
  st_drop_geometry()

# join harvest data to tract info
final = left_join(data_sum, nhd_harv_jn, by=c("Region", "State", "Perm_ID"))


# save final full dataset 
save(final, file="data/results/nhd_tracts_FULLDF.csv")




