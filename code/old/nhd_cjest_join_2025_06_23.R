## Clear workspace and console
rm(list=ls()); cat("\014")

# Load required packages
library(plyr); library(dplyr); library(magrittr); library(ggplot2)
library(sp)
library(sf)
#library(future)
#library(furrr)

# this code joins fish harvest, nhd, and cejst 
# it identifies (T/F) whether a given lake intersects a census tract 
# then binds joined lake-tracts to calculate mean flood and fire risk for a given lake
# output: 2 datasets - 1) joined harvest, climate risk data; 2) summarized risk data for each waterbody

#= SKIP=====BIND=REGIONS=======================================
# combine regional nhd data
# load all regional nhd datasets
load("data/nhd_regions/northeast_nhd.RData")
load("data/nhd_regions/midwest_nhd.RData")
load("data/nhd_regions/ngp_nhd.RData")
load("data/nhd_regions/sgp_nhd.RData")
load("data/nhd_regions/southeast_nhd.RData")
load("data/nhd_regions/southwest_nhd.RData")
load("data/nhd_regions/northwest_nhd.RData")


# create dataframes from lists - bind into single dataset
nw_df = bind_rows(nw_nhd)
ne_df = bind_rows(ne_nhd)
ngp_df = bind_rows(ngp_nhd)
sw_df = bind_rows(sw_nhd)
sgp_df = bind_rows(sgp_nhd)
se_df = bind_rows(se_nhd)
mw_df = bind_rows(mw_nhd)

# bind all regions to single dataset
nhd = bind_rows(nw_df, ne_df, ngp_df, sw_df, sgp_df, se_df, mw_df)

save(nhd, file= "data/full_nhd.RData")



#======SKIP=====NHD==HARV==BIND======================================
#load nhd data - already subset to correct fcodes
load('data/full_nhd.RData')

colnames(nhd)[colnames(nhd) == "perm_id"] = "Perm_ID"
colnames(nhd)[colnames(nhd) == "state"] = "State"
colnames(nhd)[colnames(nhd) == "istate"] = "Region"

reg = nhd %>% select("State", "Region") %>%
  unique()

nhd %<>% select(-c(fcode,area))

# load fish harvest
load('data/model_estimates_for_holly.RData')

model_est %<>% select(-Nhd_fcode)

# join harvest data to nhd - only select lakes with harvest data
nhd_harv = left_join(model_est, nhd, by=c("Perm_ID", "State"))

# remove great lakes - lake erie, lake st clair, lake huron, lake superior, lake michigan, lake ontario
gl.ids = c("156590089", "155396355", "{182CC4F2-BC28-4902-8FAF-1585CA67D246}", "{D93A3048-2CD8-4E81-9E4D-44A949E98BBB}",
           "{0BB28A37-D665-4735-A2DA-5C08014F9EEF}", "152712037")

nhd_harv %<>% filter(!(Perm_ID %in% gl.ids))

save(nhd_harv, file='data/nhd_harvest.RData')



#====LOAD=DATA========================================
# load nhd harvest data
load('data/nhd_harvest.RData')

reg = nhd_harv %>% select("State", "Region") %>%
  unique()

# count total number of states                     
sts = unique(nhd_harv$State)

# count total number of regions                   
rgs = unique(nhd_harv$Region)

# load CEJST dataset
tracts = st_read("data/CJEST_dataverse_files/CJEST-shapefile-codebook/usa/usa.shp")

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

#=====RUN national intersect analysis================================================
# test code on subset
#na_lakes2 = filter(na_lakes, Region==6)
#tract_sub2 = filter(tract_sub, Region==6)

all_intersects <- st_intersects(lake_sf, tract_sub)

save(all_intersects, file='data/all_intersects.RData') # in case crash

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
save(result_list, file='data/nhd_tracts_ALL_join.RData')


#==evaluate intersections=============================================

# load overlap data
load('data/nhd_tracts_ALL_join.RData')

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

centroids <- nhd_join

# calculate centroids
coords <- st_centroid(centroids)
 
coord2 = st_coordinates(coords)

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
save(final, file="data/nhd_tracts_FULLDF.csv")


#OLD INTERSECT OPTIONS====================================================
#intersect calculation====LOOP=============================================
# test on tiny state - rhode island
#nhd_ri = filter(lake_sf, State =="Minnesota")
#tract_ri = filter(tract_sub, State == "Minnesota")

# check that geometries are valid
# lakes = st_is_valid(nhd_ri)
# sum(lakes == FALSE)
# 
# cen = st_is_valid(tract_ri)
# sum(cen == FALSE)

st_crs(lake_sf) == st_crs(tract_sub)


# Initialize results container
overlap_results <- list()

#load datasets for loop
#waterbodies = filter(lake_sf, State == "Florida")
#census_tracts = filter(tract_sub, State == "Florida")

waterbodies = lake_sf
census_tracts = tract_sub

# Precompute common states
common_states <- intersect(unique(waterbodies$State), 
                           unique(census_tracts$State))


#loop to calculate lake-tract intersections
for (State in common_states) {
  message("Processing state: ", State)  # Progress tracking
  
  wb_state <- waterbodies %>% 
    filter(State == !!State)
  
  ct_state <- census_tracts %>% 
    filter(State == !!State)
  
  if (nrow(wb_state) == 0) next
  if (nrow(ct_state) == 0) {
    # Handle states with no tracts
    overlap_results[[State]] <- data.frame(
      waterbody_id = wb_state$Perm_ID,
      tract_id = NA,
      State = State
    )
    next
  }
  
  intersects <- st_intersects(wb_state, ct_state)
  
  state_results <- lapply(seq_along(intersects), function(i) {
    if (length(intersects[[i]]) > 0) {
      # Multiple tracts: One row per intersection
      data.frame(
        waterbody_id = wb_state$Perm_ID[i],
        tract_id = ct_state$GEOID10[intersects[[i]]],
        State = State
      )
    } else {
      # No intersections: Single row with NA
      data.frame(
        waterbody_id = wb_state$Perm_ID[i],
        tract_id = NA_character_,
        State = State
      )
    }
  }) %>% bind_rows()
  
  overlap_results[[State]] <- state_results
}

# Combine all results
final_overlaps <- bind_rows(overlap_results)

# Original count
n_distinct(waterbodies$Perm_ID)
n_distinct(lake_sf$Perm_ID)

# Processed count (should match)
n_distinct(final_overlaps$waterbody_id)

# remove great lakes 
final_overlaps %<>% filter(!(waterbody_id %in% gl.ids))

# count number of census tracts per lake
overlap_check2 = final_overlaps
overlap_check2 %<>% group_by(State, waterbody_id) %>%
  dplyr::summarize(n_tracts = n(), .groups="drop")

# save overlaps in case R crashes
save(final_overlaps, file='data/nhd_tract_overlaps_with_nas.RData')

#=====MISSING=TRACTS===SKIP==========================
# load overlap data 
load('data/nhd_tract_overlaps_with_nas.RData')

# combine overlap data with regions
final_overlaps = left_join(final_overlaps, reg, by="State")

# running into issue where some waterbody and tract state assignments don't match when on borders - returns NA
# subset NAs - then rerun at national level - join to state-level overlaps (regional runs don't work - mang incorrect )
na_overlaps = filter(final_overlaps, is.na(tract_id))

# subset non-nas for later
non_na_overlaps = filter(final_overlaps, !is.na(tract_id))

# check that non_nas + nas = total final
length(na_overlaps$waterbody_id) # 1898420
length(non_na_overlaps$waterbody_id) # 4664856
length(final_overlaps$waterbody_id) # 6563276

na_overlap_wb_ids = unique(na_overlaps$waterbody_id)

# subset nhd these waterbodies
na_lakes = filter(nhd_harv, Perm_ID %in% na_overlap_wb_ids)

na_lakes = st_as_sf(na_lakes)

#=====SKIP====rerun loop based on REGIONS - doesnt work, so many lakes have incorrect states================================

# Initialize results container
na_overlap_results <- list()

#load datasets for loop

# test on subset to start
waterbodies_na = filter(na_lakes, Region == 6)
census_tracts_na = filter(tract_sub, Region == 6)
#waterbodies = filter(lake_sf, State == "Florida")
#census_tracts = filter(tract_sub, State == "Florida")


# Precompute common regions
common_rgs <- intersect(unique(waterbodies_na$Region), 
                        unique(census_tracts_na$Region))


#loop to calculate lake-tract intersections
for (Region in common_rgs) {
  message("processing region: ", Region)  # Progress tracking
  
  wb_region <- waterbodies_na %>% 
    filter(Region == !!Region)
  
  ct_region <- census_tracts_na %>% 
    filter(Region == !!Region)
  
  if (nrow(wb_region) == 0) next
  if (nrow(ct_region) == 0) {
    # Handle states with no tracts
    overlap_results[[Region]] <- data.frame(
      waterbody_id = wb_region$Perm_ID,
      tract_id = NA,
      Region = Region
    )
    next
  }
  
  intersects <- st_intersects(wb_region, ct_region)
  
  region_results <- lapply(seq_along(intersects), function(i) {
    if (length(intersects[[i]]) > 0) {
      # Multiple tracts: One row per intersection
      data.frame(
        waterbody_id = wb_region$Perm_ID[i],
        tract_id = ct_region$GEOID10[intersects[[i]]],
        State = wb_region$State[i],
        Region = Region
      )
    } else {
      # No intersections: Single row with NA
      data.frame(
        waterbody_id = wb_region$Perm_ID[i],
        tract_id = NA_character_,
        State = wb_region$State[i],
        Region = Region
      )
    }
  }) %>% bind_rows()
  
  na_overlap_results[[Region]] <- region_results
}

# Combine all results
na_overlaps <- bind_rows(na_overlap_results)



#====OLD=======NATIONAL=JOIN======================
# do a national join of all lakes and census tracts - didn't take as long as expected and be cleaner


all_intersects <- st_intersects(lakes, tract_sub)

# Build a data.frame mapping waterbodies to tracts
result_list <- lapply(seq_along(na_intersects), function(i) {
  if (length(na_intersects[[i]]) > 0) {
    data.frame(
      waterbody_id = na_lakes$Perm_ID[i],
      tract_id = tract_sub$GEOID10[na_intersects[[i]]]
    )
  } else {
    data.frame(
      waterbody_id = na_lakes$Perm_ID[i],
      tract_id = NA_character_
    )
  }
}) %>% bind_rows()

# save intersect results in case crash
save(result_list, file='data/nhd_tracts_na_join.RData')




#parallel processing doesn't work=================================
# Set up parallel plan (adjust workers as needed)
plan(multisession, workers = 4)

# Load datasets
waterbodies <- na_lakes2
census_tracts <- tract2

# Ensure valid geometries and matching CRS
# waterbodies <- st_make_valid(waterbodies)
# census_tracts <- st_make_valid(census_tracts)
# if (st_crs(waterbodies) != st_crs(census_tracts)) {
#   census_tracts <- st_transform(census_tracts, st_crs(waterbodies))
# }

# Split waterbodies into chunks
n_chunks <- 4
waterbodies_chunks <- split(waterbodies, cut(seq_len(nrow(waterbodies)), n_chunks, labels = FALSE))

# Define the function to process each chunk
process_chunk <- function(wb_chunks, census_tracts) {
  intersects <- st_intersects(wb_chunks, census_tracts)
  tibble(
    waterbody_id = rep(wb_chunk$Perm_ID, lengths(intersects)),
    tract_id = unlist(lapply(intersects, function(x) if(length(x) == 0) NA else census_tracts$id[x])),
    state = rep(wb_chunk$State, lengths(intersects))
  )
}

# Use future_map to process in parallel
results <- future_map(
  waterbodies_chunks,
  process_chunk,
  census_tracts = census_tracts,
  .progress = TRUE  # Show progress bar
)

# Combine results
final_overlaps <- bind_rows(results)


# Original count
n_distinct(waterbodies_na$Perm_ID)
n_distinct(lake_sf$Perm_ID)

# Processed count (should match)
n_distinct(na_intersects$waterbody_id)

# count number of census tracts per lake
overlap_check2 = na_overlaps
overlap_check2 %<>% group_by(State, waterbody_id) %>%
  dplyr::summarize(n_tracts = n(), .groups="drop")

# combine state-level results with national (NA) results
all_overlaps = rbind(non_na_overlaps na_overlaps)


# save all overlaps
save(all_overlaps, file='data/nhd_tract_overlaps.csv')

#==========================================================












