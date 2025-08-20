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
library(plotly)

# Exploratory data analysis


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

# remove zero harv
data %<>% subset(harv_kg_km2 >0)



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



#====================variable scatterplots===========================
# flood risk vs harvest
fl_h = ggplot(subset(data, Region == "Northwest"), aes(fl_mn, log.harv, alpha=0.05))+
  geom_point()+
  geom_smooth()+
  facet_wrap(~Region, scales="free")

ggsave(plot = fl_h, 'figures/flood_harv.tiff', width = 12, height=6)

# pts
ht=ggplot(data, aes(fl_mn, fr_mn, color = log.harv), alpha = 0.2) +
  geom_point() +
  facet_wrap(~Region)+
  scale_fill_viridis_c()

ggsave(plot = ht, 'figures/heatmap.tiff', width = 12, height=6)


# # map
# nw_states <- map_data("state", region = c("washington", "oregon", "idaho"))
# 
# ggplot()+
#   geom_polygon(data = us, aes(x = long, y = lat, group = group),
#                fill = "grey90", color = "black", linewidth = 0.3) +
#   geom_point(data=filter(data.cl,NCA.Region=="Northwest"), aes(x = longitude, y = latitude, color=composite_class), alpha = 0.8) +
#   #scale_color_manual(values = c("Low" = "blue", "Medium" = "orange", "High" = "red")) +
#   coord_fixed(1.3) +
#   theme_minimal()


#=============#create classes===================
data.cl = data

data.cl$fl_class <- cut(
  data.cl$fl_mn,
  breaks = c(-Inf, 0.4, 0.7, Inf),
  labels = c(1,2,3), # 1 = low, 2 = mid, 3 = high
  right = FALSE, include.lowest = TRUE)

table(data.cl$fl_class)


data.cl$fr_class <- cut(
  data.cl$fr_mn,
  breaks = c(-Inf, 0.4, 0.7, Inf),
  labels = c(-1, -2, -3), # -1 = low, -2 = mid, -3 = high
  right = FALSE, include.lowest = TRUE)

table(data.cl$fr_class)

# standardize harvest data - z score/percentile, then bin
data.cl$harv_z = scale(data.cl$log.harv)

data.cl %<>% mutate(harvest_quantile = ntile(harv_z, 3))

quantile(data.cl$harv_z, probs = seq(0, 1, 0.33))

# subset data that is high harvest, and low or high risk (of either category)

df = data.cl
df %<>%   filter(harvest_quantile == 3,
                fl_class %in% c(1, 3) | fr_class %in% c(-1, -3))


# create composite classes 
df$comp_class = paste(df$fl_class, df$fr_class, sep = "_") # flood_fire

df %<>% mutate(
    class = case_when(
    comp_class == "3_-3" ~ "High Risk",
    comp_class == "3_-1" ~ "High Flood - Low Fire",
    comp_class == "2_-1" ~ "Mid Flood - Low Fire",
    comp_class == "3_-2" ~ "High Flood - Mid Fire",
    comp_class == "1_-3" ~ "Low Flood - High Fire",
    comp_class == "1_-1" ~ "Low Risk",
    comp_class == "2_-3" ~ "Mid Flood - High Fire",
    comp_class == "1_-2" ~ "Low Flood - Mid Fire",
    # add additional conditions here
    TRUE ~ NA_character_ # keeps existing value if no match
  )
)

table(df$class)
range(df$harv_kg_km2)


# harvest data very left skewed - log transform
harv_bar_withlegend = ggplot(df, aes(x=log.harv, fill=class))+
  geom_histogram()+
  facet_wrap(~Region, scales="free", nrow=2)+
  scale_fill_manual(
    values = c(
      "High Risk" = "#800080",
      "High Flood - Mid Fire" = "#4000BF",  
      "High Flood - Low Fire" = "#0000FF",
      "Mid Flood - Low Fire" = "#7A7AFF",
      "Low Flood - Mid Fire" = "#FF7A7A",
      "Low Flood - High Fire" = "#FF0000",
      "Mid Flood - High Fire" =  "#BF0040",
      "Low Risk" = "#CCCCCC"),
    breaks = c("High Risk", "High Flood - Mid Fire", "High Flood - Low Fire", "Mid Flood - Low Fire",
               "Low Flood - Mid Fire", "Low Flood - High Fire","Mid Flood - High Fire", "Low Risk"))+
  labs( x = expression("log(Harvest) (kg/km"^2*")"),
        y = "Count",
        fill = "Class")+
  theme_bw()+
  theme(
    legend.position.inside = c(0.2, 0.25),     # Moves legend inside plot area
    legend.justification = c("right", "bottom"),
    legend.background = element_rect(fill = "white", color = "grey80"),
    legend.box.background = element_rect(color = "black"),
    legend.title = element_text(size=14, face = "bold"),
    axis.title = element_text(size = 14, face = "bold"),        # Axis titles
    axis.text = element_text(size = 11, face = "bold"),         # Axis tick labels
    strip.text = element_text(size = 14, face = "bold"),        # Facet labels
    legend.text = element_text(size = 13)                       # Legend 
  )

ggsave(plot = harv_bar, 'figures/harvest_hist_byclass.tiff', width = 12, height=6)



harv_bar_nolegend = ggplot(df, aes(x=log.harv, fill=class))+
  geom_histogram()+
  facet_wrap(~Region, scales="free", nrow=2)+
  scale_fill_manual(
    values = c(
      "High Risk" = "#800080",
      "High Flood - Mid Fire" = "#4000BF",  
      "High Flood - Low Fire" = "#0000FF",
      "Mid Flood - Low Fire" = "#7A7AFF",
      "Low Flood - Mid Fire" = "#FF7A7A",
      "Low Flood - High Fire" = "#FF0000",
      "Mid Flood - High Fire" =  "#BF0040",
      "Low Risk" = "#CCCCCC"),
    breaks = c("High Risk", "High Flood - Mid Fire", "High Flood - Low Fire", "Mid Flood - Low Fire",
               "Low Flood - Mid Fire", "Low Flood - High Fire","Mid Flood - High Fire", "Low Risk"))+
  labs( x = expression("log(Harvest) (kg/km"^2*")"),
        y = "Count",
        fill = "Class")+
  theme_bw()+
  theme(
    legend.position = "none",
    #legend.position.inside = c(0.2, 0.25),     # Moves legend inside plot area
    #legend.justification = c("right", "bottom"),
    #legend.background = element_rect(fill = "white", color = "grey80"),
    #legend.box.background = element_rect(color = "black"),
    #legend.title = element_text(size=14, face = "bold"),
    axis.title = element_text(size = 14, face = "bold"),        # Axis titles
    axis.text = element_text(size = 11, face = "bold"),         # Axis tick labels
    strip.text = element_text(size = 14, face = "bold")        # Facet labels
    #legend.text = element_text(size = 13)                       # Legend 
  )

ggsave(plot = harv_bar_nolegend, 'figures/harvest_hist_byclass.tiff', width = 12, height=6)


# create map of high and low risk with high harv 
# subset data
df.sub = df
df.sub %<>% filter(class == "High Risk" | class == "Low Risk")


# create spatial sf object for plotting
df_sf <- st_as_sf(df.sub, coords = c("longitude", "latitude"), crs = 4326)


# create regional maps of classes by location
us <- map_data("state")

map = ggplot()+
  geom_polygon(data = us, aes(x = long, y = lat, group = group),
               fill = "white", color = "black", linewidth = 0.3) +
  geom_sf(data=df_sf, aes(color=class),alpha=0.1) +
  scale_color_manual(values = c("High Risk" = "#800080", "Low Risk" = "#CCCCCC")) +
  coord_sf()+
  #facet_wrap(~Region)+
  theme_bw()+
  labs(x="longitude",
       y="latitude",
       color="Class")+
  theme(legend.position = "top",
        axis.title = element_text(size = 14, face = "bold"),        # Axis titles
        axis.text = element_text(size = 11, face = "bold"),         # Axis tick labels
        strip.text = element_text(size = 14, face = "bold"))        # Facet labels
           
          
ggsave(plot = map, 'figures/map_harv.tiff', width = 10, height=6)





ggplot(data.cl, aes(x = comp_class,)) +
  geom_bar() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))


# visualize class relationships
ggplot(data.cl,  aes(comp_class), alpha=0.1)+
  geom_bar()+
  facet_wrap(~Region, scales="free")


# visualize class relationships
ggplot(data.cl,  aes(harvest_quantile, fill=fl_class), alpha=0.1)+
  geom_histogram(position="dodge")+
  facet_wrap(~Region)

ggplot(data.cl, aes(x = fl_class, y = fr_class, fill = harv_kg_km2)) +
  geom_tile() +
  facet_wrap(~ Region)





