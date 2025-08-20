## Clear workspace and console
rm(list=ls()); cat("\014")

library(sf)
library(sp)
library(tidycensus)
library(tidyverse)
library(magrittr)


#wb = st_read("data/CC_polygons/CC_polygons.shp")

wb=st_read("data/CreelCat_Dataset.gpkg", layer="CC_polygons")

#convert to sf format
spatial_wb<-st_as_sf(wb)


# join data to NCA regions
nca = read.csv('data/NCA_regions.csv')

spatial_wb = left_join(spatial_wb, nca, by="State")

# load CEJST shapefile 
ce = st_read('data/2.0-shapefile-codebook/usa/usa.shp')
ce %<>% rename(State = SF)

# join cejst data to nca regions
ce = left_join(ce, nca, by="State")


#change colnames to match creelcat
#colnames(spatial_wb)[2]<-"WaterbodyID"

#TUTORIAL ON DATA CAN BE FOUND HERE: https://walker-data.com/tidycensus/articles/basic-usage.html
# CAN GET NEW API KEY HERE: http://api.census.gov/data/key_signup.html
# 
# census_api_key("cf4ddf2692675e9d1ce4de1173d54aa42c1e7466", install=TRUE, overwrite=TRUE)
# 
# # can look up census variables here
# vars<-load_variables(year=2010, "acs5", cache=TRUE)
# 
# View(vars)
# 
# #can modify the scale by changing geography
# #variable code comes from the variable look up
# #from what I can tell ACS5 is the survey that we should rely on
# pop_size <- get_acs(geography = "tract", 
#                     variable = "B01003_001", #total population size estimate
#                     survey = "acs5", 
#                     geometry = TRUE, 
#                     shift_geo = TRUE)

#===================TEST========================
# test on subset of waterbody and cejst data
sub_wb = head(spatial_wb)

sub_ce = filter(ce, SF == "Delaware")
  
#have the waterbody CRS match the popsize crs
new_spatial_wb<-st_transform(sub_wb, st_crs(sub_ce))

# can then intersect waterbody polygons with the counties to get their data
intersect_pts<-st_intersection(new_spatial_wb, sub_ce) # it works!

#====================================================
# break up dataset by nca region and run separately on each region

# subset wb into regions
mw = filter(spatial_wb, NCA.Region == "Midwest")
ne = filter(spatial_wb, NCA.Region == "Northeast")
nw = filter(spatial_wb, NCA.Region == "Northwest")
ngp = filter(spatial_wb, NCA.Region == "Northern Great Plains")
sgp = filter(spatial_wb, NCA.Region == "Southern Great Plains")
se = filter(spatial_wb, NCA.Region == "Southeast")
sw = filter(spatial_wb, NCA.Region == "Southwest")


# subset ce into regions
mw.ce = filter(ce, NCA.Region == "Midwest")
ne.ce = filter(ce, NCA.Region == "Northeast")
nw.ce = filter(ce, NCA.Region == "Northwest")
ngp.ce = filter(ce, NCA.Region == "Northern Great Plains")
sgp.ce = filter(ce, NCA.Region == "Southern Great Plains")
se.ce = filter(ce, NCA.Region == "Southeast")
sw.ce = filter(ce, NCA.Region == "Southwest")


# run on ne
#have the waterbody CRS match the cejst crs
ne_spat<-st_transform(ne, st_crs(ne.ce))

# can then intersect waterbody polygons with the counties to get their data
intersect_ne <-st_intersection(ne_spat, ne.ce) # REVIST THIS COMMAND _ DOESNT WORK ON DATA


#calculate the median of all intersecting counties
intersect_pts_agg<-aggregate(intersect_pts$estimate, by=list(intersect_pts$WaterbodyID), FUN=mean)

colnames(intersect_pts_agg)<-c("WaterbodyID","estimate")

# convert to df and only keep waterbody id and population size estimate
pop_size_df<-data.frame(WaterbodyID=intersect_pts_agg$WaterbodyID, Population_size=intersect_pts_agg$estimate) 

##############
###RERUN THE ABOVE CODE FOR EACH CENSUS VARIABLE OF INTEREST
##############

income <- get_acs(geography = "county", 
                  variable = "B06011_001", #household income last 12 months
                  survey = "acs5", 
                  geometry = TRUE, 
                  shift_geo = TRUE)

intersect_pts<-st_intersection(new_spatial_wb, income)

intersect_pts_agg<-aggregate(intersect_pts$estimate, by=list(intersect_pts$WaterbodyID), FUN=mean)

colnames(intersect_pts_agg)<-c("WaterbodyID","estimate")

income_df<-data.frame(WaterbodyID=intersect_pts_agg$WaterbodyID, Income=intersect_pts_agg$estimate) 

age <- get_acs(geography = "county", 
               variable = "B01002_001", #median age
               survey = "acs5", 
               geometry = TRUE, 
               shift_geo = TRUE)


intersect_pts<-st_intersection(new_spatial_wb, age) 

intersect_pts_agg<-aggregate(intersect_pts$estimate, by=list(intersect_pts$WaterbodyID), FUN=mean)

colnames(intersect_pts_agg)<-c("WaterbodyID","estimate")

age_df<-data.frame(WaterbodyID=intersect_pts_agg$WaterbodyID, Age=intersect_pts_agg$estimate) 

house_size <- get_acs(geography = "county", 
                      variable = "B25010_001", #average household size
                      survey = "acs5", 
                      geometry = TRUE, 
                      shift_geo = TRUE)

intersect_pts<-st_intersection(new_spatial_wb, house_size) # can then intersect waterbody centroids with the counties to get their data

intersect_pts_agg<-aggregate(intersect_pts$estimate, by=list(intersect_pts$WaterbodyID), FUN=mean)

colnames(intersect_pts_agg)<-c("WaterbodyID","estimate")

house_df<-data.frame(WaterbodyID=intersect_pts_agg$WaterbodyID, House_size=intersect_pts_agg$estimate) # convert to df and only keep perm id and population size estimate

new_merge<-merge(pop_size_df, income_df, by="WaterbodyID")

new_merge<-merge(new_merge, age_df, by="WaterbodyID")

final_merge<-merge(new_merge, house_df, by="WaterbodyID")

write.csv(final_merge, file="waterbody_census.csv")




