## Clear workspace and console
rm(list=ls()); cat("\014")

# Load required packages
library(plyr); library(dplyr); library(magrittr); library(ggplot2)
library(lubridate); library(tidyr); library(scales); library(gridExtra)
library(tidyverse)
library(patchwork)
library(ggpattern)
library(nhdR)
library(sf)
library(sp)
library(measurements)
library(mapproj)

#================Combine NHD locations and fish=================
# loaded NHD data using matt's code "Downloading_NHD_Data" - load downloaded NHD data
load("data/all_states_nhd_for_modeling.RData")


load("data/nhd.RData")


# subset loaded NHD data using same fcodes as matt: 39004, 39009, 39010, 39011, 39012 (perenial lakes and ponds) and 43600 (reservoirs) 
fcodes.keep = c("39004", "39009", "39010","39011", "39012", "43600")
sub_nhd = lapply(full_nhd, function(df) filter(df, fcode %in% fcodes.keep))
  
# # loaded and subset nhd in arc pro - subset fcodes, added x-y coordinates to each shape, exported as table to load in here
# nhd = read.csv("data/NHDWaterbody_fcodes_coordsDD.csv")

# save as R data object to ease loading 
# save(nhd, file='data/nhd.RData')


#load nhd r data
# load('data/nhd.RData')
# 
# # select perm ids and x (long), y (lat) coords and rename
# nhd %<>% select(permanent_identifier, areasqkm, X, Y) %>%
#   rename(Perm_ID = permanent_identifier, 
#          Area_sqkm_nhd = areasqkm)


# load matt harv data 
load("data/model_estimates_for_holly.RData")

# combine nhd lat long data and model estimates by perm id
data = left_join(model_est, nhd, by="Perm_ID")

# seem to be missing locations for some model estimates - check
miss.loc = data
miss.loc %<>% subset(is.na(X)) # ~181000 waterbodies without locations but have model estimates

# convert X and Y coords from DMM to DD

# need to remove missing locations to do location conversion 
#data %<>% subset(!is.na(X))

# save combined model estimates and location data as RData
save(data, file='data/model_est_nhd.RData')

write.csv(data, 'data/model_est_nhd.csv', row.names = F)

#=================DATA VIZ=========================================
# load harv + nhd locations
load('data/model_est_nhd.RData')

#add regional link - load NCA regions
reg = read.csv('data/NCA_regions.csv')

data = left_join(data, reg, by="State")

#write data to load into arcgis
#write.csv(data, 'data/harv_nhd_region.csv', row.names = F)

# harvest by state
ggplot(data, aes(log(Harvest_kg)))+
  geom_histogram()+
  facet_wrap(~State)


# harvest by region
ggplot(data, aes(log(Harvest_kg)))+
  geom_histogram()+
  facet_wrap(~NCA.Region)


# visualize model estimates across us
us <- map_data("state")
us <- fortify(us, region="region")

gg = ggplot()
gg=gg+ geom_map(data=us, map=us,
         aes(x=long, y=lat, map_id=region),
         fill="#ffffff", color="#7f7f7f")
gg <- gg + geom_point(data=data,
                      aes(x=X, y=Y),
                      color="#cb181d", size=1, alpha=1/10)
gg <- gg + coord_map("albers", lat0=39, lat1=45)
gg <- gg + theme_map()
gg









