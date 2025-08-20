## Clear workspace and console
rm(list=ls()); cat("\014")

# Load required packages
library(plyr); library(dplyr); library(magrittr); library(ggplot2)
library(tidyverse)
library(patchwork)
library(sp)
library(sf)
library(mapproj)
library(maps)
library(ggthemes)
library(GGally)
library(ggtern)
library(plotly)

# this code performs 
# 1. joins between nhd harv data and cjest dataset, then transform point geometry to X,Y 
# 2. calculates vulnerability indices
# 3. exploratory data analysis for waterbody harvest vs climate vulnerability data


#==1.SKIP=DATAJOIN==DROP=GEOMETRY=========================
# load harvest + census ID dataset
load('data/nhd_cjest_joined.Rdata')

lake_points$harv_kg_km2 = lake_points$Harvest_kg/lake_points$Area_sqkm
lake_points %<>% rename("GEOID10" = "nearest_tract_GEOID")
lake_points$GEOID10 = as.numeric(lake_points$GEOID10)

# load census data
cjest = read.csv('data/CJEST_dataverse_files/1.0-communities.csv')
cjest %<>% rename("GEOID10" = "Census.tract.2010.ID")

# join lake points to cjest data
data = left_join(lake_points, cjest, by="GEOID10")

# save as rdata
save(data, file='data/harv_cjest_joined.RData')


# join data to NCA regions
nca = read.csv('data/NCA_regions.csv')

data = left_join(data, nca, by="State")

# NaN harv_kg_km2 to 0 harvest
data$harv_kg_km2[data$harv_kg_km2 == "NaN"] = 0

data %<>% rename("ag_loss_perc" = "Expected.agricultural.loss.rate..Natural.Hazards.Risk.Index...percentile.",
                 "build_loss_perc" = "Expected.building.loss.rate..Natural.Hazards.Risk.Index...percentile.",
                 "pop_loss_perc" = "Expected.population.loss.rate..Natural.Hazards.Risk.Index...percentile.",
                 "flood_risk_perc" = "Share.of.properties.at.risk.of.flood.in.30.years..percentile.",
                 "fire_risk_perc" = "Share.of.properties.at.risk.of.fire.in.30.years..percentile.")

# create index of number of climate risk percentiles >75% for each waterbody
data$ag_loss_ind = ifelse(data$ag_loss_perc >= 75, 1, 0)
data$build_loss_ind = ifelse(data$build_loss_perc >= 75, 1, 0)
data$pop_loss_ind = ifelse(data$pop_loss_perc >= 75, 1, 0)
data$flood_risk_ind = ifelse(data$flood_risk_perc >= 75, 1, 0)
data$fire_risk_ind = ifelse(data$fire_risk_perc >= 75, 1, 0)

# save as geodatabase
st_write(data, "data/harv_cjest.gpkg", layer = "harv_cjest", driver = "GPKG")

# convert geometry column to X Y columns - save as csv

# 1. Extract coordinates
coords <- st_coordinates(data)
data$longitude <- coords[,1]
data$latitude  <- coords[,2]

# 2. Drop geometry and keep as data frame
lake_points_df <- data %>%
  st_drop_geometry()

# subset columns of interest and save 
colnames(lake_points_df)
lake_points_df %<>% select(c(1:12,24:25,29,32,35,37:46,48,50,52, 143:150))

# Save as CSV
save(lake_points_df, file="data/harv_cjest_latlong.RData")

# save as geodatabase to use in arcgis



#==2.=EDA=================================

# load data
load("data/nhd_tracts_FULLDF.csv")

data = final

str(data)

data %<>% rename(harv_kg_km2 = Harvest_kg)

data$log.harv = log(data$harv_kg_km2+1)

# rename regions to names 
data$Region[data$Region == 0] = "Midwest"
data$Region[data$Region == 1] = "Northeast"
data$Region[data$Region == 2] = "Northern Great Plains"
data$Region[data$Region == 3] = "Southeast"
data$Region[data$Region == 4] = "Southwest"
data$Region[data$Region == 5] = "Southern Great Plains"
data$Region[data$Region == 6] = "Northwest"



#=================variable histograms============================

# Data distributions
# plot histograms of variables of interest
ggplot(data, aes(harv_kg_km2))+
  geom_histogram()+
  facet_wrap(~Region, scales="free")

# harvest data very left skewed - log transform
ggplot(data, aes(log(harv_kg_km2+1)))+
  geom_histogram()+
  facet_wrap(~Region, scales="free")

# flood risk
ggplot(data, aes(fl_mn))+
  geom_histogram()+
  facet_wrap(~Region, scales="free")

# fire risk
ggplot(data, aes(fr_mn))+
  geom_histogram()+
  facet_wrap(~Region, scales="free")


#======variable relationships===================

# test removing zero harvest sites
data.noz = filter(data, harv_kg_km2 >0)

# subset data into regions
mw = filter(data.noz, NCA.Region == "Midwest")
ne = filter(data.noz, NCA.Region == "Northeast")
nw = filter(data.noz, NCA.Region == "Northwest")
ngp = filter(data.noz, NCA.Region == "Northern Great Plains")
sgp = filter(data.noz, NCA.Region == "Southern Great Plains")
se = filter(data.noz, NCA.Region == "Southeast")
sw = filter(data.noz, NCA.Region == "Southwest")


#===============CLUSTERING==========================


#=Option 1 - Quantile-Based Classification with Ternary Groups=============
# 1. define quantiles - Assign tercile categories (Low/Medium/High)
data.cl <- data %>%
  mutate(
    flood_class = case_when(
      ntile(flood_risk_perc, 3) == 1 ~ "Low",
      ntile(flood_risk_perc, 3) == 2 ~ "Medium",
      ntile(flood_risk_perc, 3) == 3 ~ "High"
    ),
    fire_class = case_when(
      ntile(fire_risk_perc, 3) == 1 ~ "Low",
      ntile(fire_risk_perc, 3) == 2 ~ "Medium",
      ntile(fire_risk_perc, 3) == 3 ~ "High"
    ),
    harvest_class = case_when(
      ntile(log.harv, 3) == 1 ~ "Low",
      ntile(log.harv, 3) == 2 ~ "Medium",
      ntile(log.harv, 3) == 3 ~ "High"
    )
  )

# 2. create composite classes 
data.cl %<>%
  mutate(composite_class = case_when(
      flood_class == "High" & fire_class == "High" ~ "Critical", # high flood and fire risk
      flood_class == "Low" & fire_class == "Low" & harvest_class == "High" ~ "Priority Conservation", # low fire and flood, high harvest
      TRUE ~ "Moderate"))

# visualize
# ternary plot
nw.tern=ggtern(filter(data.cl,NCA.Region=="Northwest"), aes(flood_risk_perc, fire_risk_perc, log.harv, color = composite_class)) +
  geom_point() +
  facet_wrap(~NCA.Region)+
  theme_minimal()

tern=ggtern(data.cl, aes(flood_risk_perc, fire_risk_perc, log.harv, color = composite_class)) +
  geom_point() +
  facet_wrap(~NCA.Region, nrow=2)+
  theme_minimal()

ggsave(plot = tern, 'figures/ternary_quantiles.tiff', width = 12, height=6)


# heatmap
ggplot(filter(data.cl,NCA.Region=="Northwest"), aes(flood_risk_perc, fire_risk_perc, fill = log.harv)) +
  geom_tile() +
  scale_fill_viridis_c()

# map
nw_states <- map_data("state", region = c("washington", "oregon", "idaho"))

ggplot()+
  geom_polygon(data = us, aes(x = long, y = lat, group = group),
             fill = "grey90", color = "black", linewidth = 0.3) +
  geom_point(data=filter(data.cl,NCA.Region=="Northwest"), aes(x = longitude, y = latitude, color=composite_class), alpha = 0.8) +
  #scale_color_manual(values = c("Low" = "blue", "Medium" = "orange", "High" = "red")) +
  coord_fixed(1.3) +
  theme_minimal()


us <- map_data("state")

map.tern = ggplot()+
  geom_polygon(data = us, aes(x = long, y = lat, group = group),
               fill = "grey90", color = "black", linewidth = 0.3) +
  geom_point(data=data.cl, aes(x = longitude, y = latitude, color=composite_class), alpha = 0.2) +
  #scale_color_manual(values = c("Low" = "blue", "Medium" = "orange", "High" = "red")) +
  coord_fixed(1.3) +
  theme_minimal()

ggsave(plot = map.tern, 'figures/map_quantiles.tiff', width = 10, height=6)


#================Option 2 - Continuous Composite Index with Z-Scores============
# 1. Normalize and Weight:
data.cl2 <- data %>%
  mutate(flood_z = scale(flood_risk_perc),
         fire_z = scale(fire_risk_perc),
         harvest_z = scale(log.harv))
         # # Weighted score (adjust weights as needed)
         # flood_score = (-0.5 * flood_z) + (0.5 * harvest_z), # flood, harv
         # fire_score = (-0.5 * fire_z) + (0.5 * harvest_z), # fire, harv
         # fl_fr_score = (-0.33 * flood_z) + (-0.33 * fire_z) + (0.34 * harvest_z)) # flood, fire, harv


ggplot(data.cl2, aes(harvest_z))+
  geom_histogram()+
  facet_wrap(~NCA.Region, scales="free")

#The formula combines the three risk/benefit factors into a single score to rank or classify lakes.
#Lakes with high flood/fire risk and low harvest will have the lowest composite scores 
#(potentially indicating higher management concern).

#Lakes with low flood/fire risk and high harvest will have the highest scores 
# (potentially indicating higher conservation or harvest priority).

# 2. Classify by score quantiles # FIX NAS START HERE
data.cl2 %<>%
  mutate(
    flood_class = case_when(
      ntile(flood_z, 3) == 1 ~ "lowflood",
      ntile(flood_z, 3) == 2 ~ "midflood",
      ntile(flood_z, 3) == 3 ~ "highflood"),
    fire_class = case_when(
      ntile(fire_z, 3) == 1 ~ "lowfire",
      ntile(fire_z, 3) == 2 ~ "midfire",
      ntile(fire_z, 3) == 3 ~ "highfire"),
    harvest_class = case_when(
      ntile(harvest_z, 3) == 1 ~ "lowharv",
      ntile(harvest_z, 3) == 2 ~ "midharv",
      ntile(harvest_z, 3) == 3 ~ "highharv"),
      )

# identify which lakes have match of fire and flood risk, which dont
data.cl2$fl_fr_class = paste(data.cl2$flood_class, data.cl2$fire_class, sep="_")
data.cl2$class = paste(data.cl2$fl_fr_class, data.cl2$harvest_class, sep="_")

summary(data.cl2)


# 3D chart - too much data and doesnt say much 
fig <- plot_ly(filter(data.cl2, NCA.Region=="Northwest"), x = ~flood_z, y = ~fire_z, z = ~harvest_z, color = ~composite_class, colors = c('#BF382A',"orange", '#0C4B8E'))
fig <- fig %>% add_markers()
fig <- fig %>% layout(scene = list(xaxis = list(title = 'Flood Risk'),
                                   yaxis = list(title = 'Fire Risk'),
                                   zaxis = list(title = 'Fish Harvest')))


# ternary plot
tern.z=ggtern(data.cl2, aes(flood_risk_perc, fire_risk_perc, log.harv, color = composite_class)) +
  geom_point(alpha = 0.2) +
  facet_wrap(~NCA.Region, nrow=2)+
  theme_minimal()

ggsave(plot=tern.z, 'figures/ternary_z.tiff', width = 12, height=6)



ggsave(plot=z3d, 'figures/z_3d.tiff', width = 12, height=6)
  
  
# z score histograms by region 
ggplot(data.cl2, aes(flood_score))+
  geom_histogram(aes(fill=flood_class))+
  facet_wrap(~NCA.Region, nrow=2, scales='free')+
  theme_minimal()

ggplot(data.cl2, aes(fire_score))+
  geom_histogram(aes(fill=fire_class))+
  facet_wrap(~NCA.Region, nrow=2, scales='free')+
  theme_minimal()

ggplot(data.cl2, aes(composite_score))+
  geom_histogram(aes(fill=composite_class))+
  facet_wrap(~NCA.Region, nrow=2, scales='free')+
  theme_minimal()



us <- map_data("state")

# composite score map
map.z = ggplot()+
  geom_polygon(data = us, aes(x = long, y = lat, group = group),
               fill = "grey90", color = "black", linewidth = 0.3) +
  geom_point(data=data.cl2, aes(x = longitude, y = latitude, color=composite_class), alpha = 0.2) +
  #scale_color_manual(values = c("Low" = "blue", "Medium" = "orange", "High" = "red")) +
  coord_fixed(1.3) +
  theme_minimal()

ggsave(plot = map.z, 'figures/map_zscore.tiff', width = 10, height=6)

# flood harv map
map.fl = ggplot()+
  geom_polygon(data = us, aes(x = long, y = lat, group = group),
               fill = "grey90", color = "black", linewidth = 0.3) +
  geom_point(data=data.cl2, aes(x = longitude, y = latitude, color=flood_class), alpha = 0.2) +
  #scale_color_manual(values = c("Low" = "blue", "Medium" = "orange", "High" = "red")) +
  coord_fixed(1.3) +
  theme_minimal()

ggsave(plot = map.fl, 'figures/map_flood_z.tiff', width = 10, height=6)

# fire harv map
map.fl = ggplot()+
  geom_polygon(data = us, aes(x = long, y = lat, group = group),
               fill = "grey90", color = "black", linewidth = 0.3) +
  geom_point(data=data.cl2, aes(x = longitude, y = latitude, color=flood_class), alpha = 0.2) +
  #scale_color_manual(values = c("Low" = "blue", "Medium" = "orange", "High" = "red")) +
  coord_fixed(1.3) +
  theme_minimal()

ggsave(plot = map.fl, 'figures/map_flood_z.tiff', width = 10, height=6)





#Option 3 - k-Means Clustering for Multivariate Groups==================================
# 1. Normalize and Weight:
# Prepare data matrix
data_matrix <- data %>% select(flood_risk_perc, fire_risk_perc, log.harv) %>% scale() # standardize data

# Find optimal clusters (e.g., 8 groups)
set.seed(123)
gc()
k <- kmeans(data_matrix, centers = 8, nstart = 25, algorithm="Lloyd")

cluster_table <- as.data.frame(k$centers) #This returns a matrix where each row is a cluster and each column is a variable,
                                          #showing the average (mean) value for that variable in the cluster
cluster_table$size <- k$size

data$cluster <- as.factor(k$cluster)

# Visualize clusters (3D plot or pairwise scatterplots)
plot_ly(data, x = ~flood_risk_perc, y = ~fire_risk_perc, z = ~log.harv, color = ~cluster, 
        type = "scatter3d",
        mode = "markers")


# cluster histograms by region 
ggplot(data, aes(as.numeric(cluster)))+
  geom_histogram(aes(fill=cluster))+
  facet_wrap(~NCA.Region, nrow=2, scales='free')+
  theme_minimal()

us <- map_data("state")

map.k = ggplot()+
  geom_polygon(data = us, aes(x = long, y = lat, group = group),
               fill = "grey90", color = "black", linewidth = 0.3) +
  geom_point(data=data, aes(x = longitude, y = latitude, color=cluster), alpha = 0.2) +
  #scale_color_manual(values = c("Low" = "blue", "Medium" = "orange", "High" = "red")) +
  coord_fixed(1.3) +
  theme_minimal()

ggsave(plot = map.k, 'figures/map_kmean.tiff', width = 10, height=6)






#Option 4 -  Bivariate Risk-Harvest Matrix
# 1. classify lakes according to quantiles, put into 4 categories with 25% thresholds

data.cl4 <- data %>%
  mutate(
    risk_quantile = ntile(flood_risk_perc + fire_risk_perc, 4),
    harvest_quantile = ntile(log.harv, 4),
    action = case_when(
      risk_quantile >= 3 & harvest_quantile >= 3 ~ "Monitor", # high risk, high harv
      risk_quantile >= 3 & harvest_quantile <= 1 ~ "Restore + Protect", # high risk, low harv
      risk_quantile <= 1 & harvest_quantile >= 3 ~ "Expand Harvest", # low risk, high harv
      TRUE ~ "Baseline Monitoring" # low risk, low harv 
    )
  )
  



# plot waterbody locations, color by CJEST data========================
# Basic plot of points
test=ggplot(data = lake_points) +
  #geom_point(aes(color=permanent_))+
  geom_sf(aes(size = harv_kg_km2, color= nearest_tract_GEOID)) +  # Example: color by State, size by Harvest_k
  theme_minimal()+
  theme(legend.position ="none")


#ggsave('figures/test2.png')










