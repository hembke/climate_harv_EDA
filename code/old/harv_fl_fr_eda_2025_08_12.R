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
library(wesanderson)
library(biscale)
library(cowplot)
library(ggridges)
library(ggalluvial)
library(stringr)
library(cartogram)

# Exploratory data analysis of fisheries harvest (kg/km2), and
# projected percentage of properties at risk of flooding and wildfire (standardized to percentile)
# for lakes in the continental US


#===LOAD DATA=================================

# load data
load("data/nhd_tracts_FULLDF.Rdata")

data = final

#str(data)

data %<>% rename(harv_kg_km2 = Harvest_kg)

data$log.harv = log(data$harv_kg_km2+1)


# create harvest quantile column
data %<>% mutate(harvest_quantile = ntile(log.harv, 3))


# rename regions to names 
data$Region[data$Region == 0] = "Midwest"
data$Region[data$Region == 1] = "Northeast"
data$Region[data$Region == 2] = "Northern Plains"
data$Region[data$Region == 3] = "Southeast"
data$Region[data$Region == 4] = "Southwest"
data$Region[data$Region == 5] = "Southern Plains"
data$Region[data$Region == 6] = "Northwest"

# remove zero harv
#data %<>% subset(harv_kg_km2 >0)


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

# MANUALLY CALCULATE CLASSES=============================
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




# BIVARIATE CLASSES - ALL QUANTILES==========================

#create bivariate flood-fire class
data.cl = bi_class(data.cl , x = fl_mn, y = fr_mn, style = "quantile", dim = 3)
data.cl %<>% rename(bi_fl_fr = bi_class) 

#create bivariate flood-harvest class
data.cl = bi_class(data.cl , x = fl_mn, y = log.harv, style = "quantile", dim = 3)
data.cl %<>% rename(bi_fl_hv = bi_class) 

#create bivariate fire-harvest class
data.cl = bi_class(data.cl , x = fr_mn, y = log.harv, style = "quantile", dim = 3)
data.cl %<>% rename(bi_fr_hv = bi_class) 


#summarize data by region for summary table and plotting
reg_sum = data.cl
reg_sum %<>% 
  group_by(Region) %>%
  summarise(mn.harv = mean(log.harv, na.rm=T),
            max.harv = max(log.harv, na.rm=T),
            mn.fl = mean(fl_mn, na.rm=T),
            mn.fr = mean(fr_mn, na.rm=T),
            n.lakes = n(),
            pct.hiharv = 100 * sum(harvest_quantile == 3, na.rm = TRUE) / n.lakes,
            pct.hiflhifr = 100 * sum(bi_fl_fr == "3-3", na.rm = TRUE) / n.lakes,
            pct.hifr = 100 * sum(bi_fl_fr == "1-3", na.rm = TRUE) / n.lakes,
            pct.hifl = 100 * sum(bi_fl_fr == "3-1", na.rm = TRUE) / n.lakes,
            pct.low = 100 * sum(bi_fl_fr == "1-1", na.rm = TRUE) / n.lakes
            )


# summarize data for high harvest lakes            
reg_sum_hi = data.cl
reg_sum_hi %<>% 
  filter(harvest_quantile==3) %>%
  group_by(Region) %>%
  summarise(mn.harv = mean(log.harv, na.rm=T),
            max.harv = max(log.harv, na.rm=T),
            mn.fl = mean(fl_mn, na.rm=T),
            mn.fr = mean(fr_mn, na.rm=T),
            n.lakes = n(),
            pct.hiharv = 100 * sum(harvest_quantile == 3, na.rm = TRUE) / n.lakes,
            pct.hiflhifr = 100 * sum(bi_fl_fr == "3-3", na.rm = TRUE) / n.lakes,
            pct.hifr = 100 * sum(bi_fl_fr == "1-3", na.rm = TRUE) / n.lakes,
            pct.hifl = 100 * sum(bi_fl_fr == "3-1", na.rm = TRUE) / n.lakes,
            pct.low = 100 * sum(bi_fl_fr == "1-1", na.rm = TRUE) / n.lakes
  )


# create spatial sf object for plotting
df_sf <- st_as_sf(data.cl, coords = c("longitude", "latitude"), crs = 4326)


# load NCA regions shapefile
regions_sf_org <- st_read("data/NCA_reg_shape/NCA_Regions.shp") 
regions_sf_org %<>% select(c("RegionName","geometry")) %>%
  rename(Region = RegionName)
regions_sf_org$Region[regions_sf_org$Region == "Northern Great Plains"] = "Northern Plains"

# join regions to regional summaries
regions_sf = left_join(regions_sf_org, reg_sum, by="Region")
regions_sf_hi = left_join(regions_sf_org, reg_sum_hi, by="Region")


# regions map
reg.map = 
  geom_sf(data = regions_sf, aes(fill=Region))+
  #scale_fill_gradientn(colours=pal)+
  #scale_color_manual(values = c("High Risk" = "#800080", "Low Risk" = "#CCCCCC")) +
  coord_sf()+
  theme_bw()+
  labs(x="longitude",
       y="latitude")+
  theme(legend.position = "top",
        axis.title = element_text(size = 14, face = "bold"),        # Axis titles
        axis.text = element_text(size = 11, face = "bold"),         # Axis tick labels
        strip.text = element_text(size = 14, face = "bold"))        # Facet labels


# print(regions_sf)
# plot(st_geometry(regions_sf))

# # create regional maps of classes by location
# us <- map_data("state") %>%
#   rename(State=region)
# 
# 
# Plot with geom_sf
# ggplot() +
#   geom_sf(data = regions_sf, aes(fill = Region), color = "black", linewidth = 0.7)


#=====================####SINGLE VARIABLE=======================================

#cartogram of regional summaries - number of lakes==============================
# Create the cartogram scaled by number of lakes per region
n_carto_sf <- cartogram_ncont(regions_sf, weight = "n.lakes")

pal <- wes_palette("Zissou1", 100, type = "continuous")

n.cart = ggplot() +
  geom_sf(data = n_carto_sf, aes(fill = n.lakes), color=NA, alpha=0.7) +
  geom_sf(data = regions_sf, fill = NA, color = "black", linewidth = 0.5)+
  geom_sf_text(data = n_carto_sf, aes(label = n.lakes), size = 3, color = "black")+
  scale_fill_gradientn(colours=pal)+
  labs(x="",
       y="",
       fill="Number of Lakes")+
  #labs(title = "Cartogram of Regions Scaled by Number of Lakes") +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.key.height = unit(1, "cm"),
    legend.key.width = unit(1.5, "cm"),
    legend.spacing.y = unit(0.5, "cm"),
    legend.text = element_text(size = 9),
    legend.box.margin = margin(10, 10, 10, 10)
  )

ggsave(plot=n.cart, 'figures/n_lakes_carto.png', height=8, width=10)

# Create the cartogram scaled by percent of high harvest lakes per region
hiharv_carto_sf <- cartogram_ncont(regions_sf, weight = "pct.hiharv")

pal <- wes_palette("Zissou1", 100, type = "continuous")

harv.cart = ggplot() +
  geom_sf(data = hiharv_carto_sf, aes(fill = pct.hiharv), color=NA, alpha=0.7) +
  geom_sf(data = regions_sf, fill = NA, color = "black", linewidth = 0.5)+
  #geom_sf_text(data = hiharv_carto_sf, aes(label = pct.hiharv), size = 3, color = "black")+
  scale_fill_gradientn(colours=pal, limits=c(0,100))+
  labs(x="",
       y="",
       fill="% Lakes - High Harvest")+
  #labs(title = "Cartogram of Regions Scaled by Number of Lakes") +
  theme_minimal() +
  theme(
    legend.position = "top",
    legend.key.height = unit(1, "cm"),
    legend.key.width = unit(1.5, "cm"),
    legend.spacing.y = unit(0.5, "cm"),
    legend.text = element_text(size = 9),
    legend.box.margin = margin(10, 10, 10, 10)
  )






#===========harvest map, histograms, regional density============================
# create map of harvest across US - all harvest, then panel of high harvest

pal <- wes_palette("Zissou1", 100, type = "continuous")

logharv_range <- range(df_sf$log.harv, na.rm = TRUE)

#all harvest
harv.map = ggplot()+
  geom_sf(data = regions_sf, fill = NA, color = "black", linewidth = 0.7)+
  geom_sf(data=df_sf, aes(color=log.harv),alpha=0.01) +
  scale_color_gradientn(colours=pal, limits = logharv_range)+
  #scale_color_manual(values = c("High Risk" = "#800080", "Low Risk" = "#CCCCCC")) +
  coord_sf()+
  #facet_wrap(~Region)+
  theme_bw()+
  labs(x="longitude",
       y="latitude",
       color="Log(Harvest+1) (km/km2)")+
  theme(legend.position = "top",
        axis.title = element_text(size = 14, face = "bold"),        # Axis titles
        axis.text = element_text(size = 11, face = "bold"),         # Axis tick labels
        strip.text = element_text(size = 14, face = "bold"))        # Facet labels

ggsave(plot = harv.map, 'figures/map_harv.png', width = 10, height=6)

# harvest by region histogram
harv_bar= ggplot(df_sf, aes(x=log.harv, fill=Region, group=Region))+
  geom_histogram(position="dodge")+
  labs( x = expression("log(Harvest+1) (kg/km"^2*")"),
        y = "Count",
        color = "Region")+
  theme_bw()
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

ggsave(plot = harv_bar, 'figures/harvest_hist_region.png', width = 12, height=6)


# harvest density plot by region
ggplot(data.cl, aes(
  x = log.harv,             # continuous variable on x-axis
  y = Region,              # categorical variable on y-axis
  fill = Region
)) +
  geom_density_ridges(alpha = 0.7, scale = 1, rel_min_height = 0.01) +  # stacked densities
  scale_x_continuous(limits=c(5,9))+
  labs(
    x = expression("log(Harvest+1) (kg/km"^2*")"),
    y = "Region"
  ) +
  theme_bw() +
  theme(
    axis.title = element_text(size = 14, face = "bold"),
    axis.text = element_text(size = 11, face = "bold"),
    legend.position = "none"
  )


#==================regional summaries=================

# pie charts for % high harvest lakes by region
library(purrr)

# Function to create pie chart and save as png for a region
make_pie <- function(region, value) {
  df <- data.frame(
    group = c("High Harvest", "Other"),
    percent = c(value, 100 - value)
  )
  df <- df %>%
    dplyr::mutate(
      ypos = cumsum(percent) - 0.5 * percent    # Calculate label positions
    )
  
  gg <- ggplot(df, aes(x = "", y = percent, fill = group)) +
    geom_col(width = 1) +
    coord_polar(theta = "y") +
    scale_fill_manual(values = c("High Harvest" = "#E69F00", "Other" = "#CCCCCC")) +
    #geom_text(aes(y = ypos, label = ifelse(group == "High Harvest", paste0(round(percent,1), "%"), "")),
     #         color = "black", size = 5) +   # Add label only for High Harvest slice
    theme_void() +
    theme(legend.position = "none")
  
  # Save each pie chart
  ggsave(paste0("figures/reg_pies/pie_", region, ".png"), gg, width = 2, height = 2)
  
  return(paste0("figures/reg_pies/pie_", region, ".png"))
}

pie_files <- map2_chr(reg_sum$Region, reg_sum$pct.hiharv, make_pie)

# create regional bar plots of percent in each category 
lg_regions_sf = select(regions_sf, c(1,8:12))
lg_regions_sf %<>% pivot_longer(!c(Region,geometry), names_to="class", values_to ="pct")


# Reverse harvest_quantile order by setting factor levels before plotting
lg_regions_sf$class <- factor(
  lg_regions_sf$class,
  levels = c("pct.low","pct.hifl","pct.hifr","pct.hiflhifr"))


pct_range <- range(lg_regions_sf$pct,na.rm=T)

# regional bar plots - all lakes 
make_bar <- function(region, value_df) {
  # value_df should have columns: class and pct for the given region
  gg <- ggplot(value_df, aes(y=pct, x= class, fill = class)) +
    geom_col(width=1) +
    scale_fill_manual(values=c("#d3d3d3","#169dd0","#dd6a29","#174f28"),
                      breaks= c("pct.low","pct.hifl","pct.hifr","pct.hiflhifr"),
                      labels=c("low risk","high flood","high fire","high risk"))+
    # labs(x = "Class", y = "Percentage", fill = "Class", 
    #      title = paste("Region:", region)) +
    coord_flip()+
    scale_y_continuous(limits=c(0, 45))+
    theme_minimal() +
    labs(x="",y="", fill="Class")+
    theme(legend.position = "none",
          axis.text.y = element_blank())
  
  # Save each bar plot
  filename <- paste0("figures/reg_bar_all/bar_", region, ".png")
  ggsave(filename, gg, width = 3, height = 1)
  
  return(filename)
}
  
# Split data by region and create/save plots
bar_files <- lg_regions_sf %>%
  group_split(Region) %>%
  map_chr(~ make_bar(unique(.x$Region), .x))




# create regional bar plots of percent in each category - high harvest lakes
lg_regions_sf_hi = select(regions_sf_hi, c(1,8:12))
lg_regions_sf_hi %<>% pivot_longer(!c(Region,geometry), names_to="class", values_to ="pct")


# Reverse harvest_quantile order by setting factor levels before plotting
lg_regions_sf_hi$class <- factor(
  lg_regions_sf_hi$class,
  levels = c("pct.low","pct.hifl","pct.hifr","pct.hiflhifr"))



# regional bar plots - high harvest lakes 

make_bar2 <- function(region, value_df) {
  # value_df should have columns: class and pct for the given region
  gg <- ggplot(value_df, aes(y=pct, x= class, fill = class)) +
    geom_col(width=1) +
    scale_fill_manual(values=c("#d3d3d3","#169dd0","#dd6a29","#174f28"),
                      breaks= c("pct.low","pct.hifl","pct.hifr","pct.hiflhifr"),
                      labels=c("low risk","high flood","high fire","high risk"))+
    # labs(x = "Class", y = "Percentage", fill = "Class", 
    #      title = paste("Region:", region)) +
    coord_flip()+
    scale_y_continuous(limits=c(0, 45))+
    theme_minimal() +
    labs(x="",y="", fill="Class")+
    theme(legend.position = "none",
          axis.text.y = element_blank())
  
  # Save each bar plot
  filename <- paste0("figures/reg_bar_hi/bar_", region, ".png")
  ggsave(filename, gg, width = 3, height = 1)
  
  return(filename)
}

# Split data by region and create/save plots
bar_files <- lg_regions_sf_hi %>%
  group_split(Region) %>%
  map_chr(~ make_bar2(unique(.x$Region), .x))






#==================risk boxplots and maps=================
df_sf$Region <- as.factor(df_sf$Region)
df_sf$harvest_quantile <- as.factor(df_sf$harvest_quantile)

table(df_sf$Region)
table(df_sf$harvest_quantile)

table(df_sf$Region, df_sf$harvest_quantile)

str(df_sf)

# create risk map palettes

# Define your three base colors (hex codes or color names)
fl_colors = c("#CCCCCC", "#7A7AFF", "#0000FF")  # example: green, orange, purple
fr_colors = c("#CCCCCC", "#FF7A7A", "#FF0000")

# Create a palette function that can generate any number of colors
fl_palette <- colorRampPalette(fl_colors)
fr_palette = colorRampPalette(fr_colors)

# Generate 100 colors for a smooth gradient
pal_fl <- fl_palette(100)
pal_fr <- fr_palette(100)

library(stringr)

# Example: wrapping y-axis labels (if your labels are in a factor variable)
levels(df$YourFactor) <- str_wrap(levels(df$YourFactor), width = 10)  # wrap every 10 characters


# box plot of flood risk by region, map of flood risk
bp.fl = ggplot(df_sf, aes(
  x = Region,
  y = fl_mn * 100,                       # flood risk in percent
  fill = harvest_quantile,
  group = interaction(Region, harvest_quantile)              # group for dodging side-by-side
)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +  # dodge to separate boxes per region
  scale_fill_manual(values = c(
    "1" = "#50a3b8",  # color for harvest quantile 1
    "2" = "#e0be28",  # color for harvest quantile 2
    "3" = "#ef4a02"),   # color for harvest quantile 3
    labels=c("1"="<33",
             "2"="33-66",
             "3"=">66")
    ) +
  theme_bw()+
  labs(y="Flood Risk (%)",
       x="",
       fill="Harvest (Percentile)")+
  coord_flip()+
  theme(legend.position = "top",
        axis.title = element_text(size = 14, face = "bold"),        # Axis titles
        axis.text = element_text(size = 11, face = "bold"),         # Axis tick labels
        strip.text = element_text(size = 14, face = "bold"))   

ggsave(plot = bp.fl, 'figures/boxplot_flood.tiff', width = 8, height=8)


#all flood risk map
fl.map = ggplot()+
  geom_polygon(data = us, aes(x = long, y = lat, group = group),
               fill = "white", color = "black", linewidth = 0.3) +
  geom_sf(data=df_sf, aes(color=fl_mn*100),alpha=0.01) +
  scale_color_gradientn(colours=pal_fl)+
  #scale_color_manual(values = c("High Risk" = "#800080", "Low Risk" = "#CCCCCC")) +
  coord_sf()+
  #facet_wrap(~Region)+
  theme_bw()+
  labs(x="longitude",
       y="latitude",
       color="Flood Risk (%)")+
  theme(legend.position = "top",
        axis.title = element_text(size = 14, face = "bold"),        # Axis titles
        axis.text = element_text(size = 11, face = "bold"),         # Axis tick labels
        strip.text = element_text(size = 14, face = "bold"))        # Facet labels

ggsave(plot = fl.map, 'figures/map_flood.tiff', width = 10, height=6)

# fire risk
# box plot of fire risk by region, map of fire risk
bp.fr = ggplot(df_sf, aes(
  x = Region,
  y = fr_mn * 100,                       # flood risk in percent
  fill = harvest_quantile,
  group = interaction(Region, harvest_quantile)              # group for dodging side-by-side
)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +  # dodge to separate boxes per region
  scale_fill_manual(values = c(
    "1" = "#50a3b8",  # color for harvest quantile 1
    "2" = "#e0be28",  # color for harvest quantile 2
    "3" = "#ef4a02"),   # color for harvest quantile 3
    labels=c("1"="<33",
             "2"="33-66",
             "3"=">66")
  ) +
  scale_y_continuous(limits = c(0, 100)) +
  theme_bw()+
  labs(y="Fire Risk (%)",
       x="",
       fill="Harvest (Percentile)")+
  coord_flip()+
  theme(legend.position = "top",
        axis.title = element_text(size = 14, face = "bold"),        # Axis titles
        axis.text = element_text(size = 11, face = "bold"),         # Axis tick labels
        strip.text = element_text(size = 14, face = "bold"))   

ggsave(plot = bp.fr, 'figures/boxplot_fire.tiff', width = 8, height=8)


#all fire risk map
fr.map = ggplot()+
  geom_polygon(data = us, aes(x = long, y = lat, group = group),
               fill = "white", color = "black", linewidth = 0.3) +
  geom_sf(data=df_sf, aes(color=fr_mn*100),alpha=0.01) +
  scale_color_gradientn(colours=pal_fr)+
  #scale_color_manual(values = c("High Risk" = "#800080", "Low Risk" = "#CCCCCC")) +
  coord_sf()+
  #facet_wrap(~Region)+
  theme_bw()+
  labs(x="longitude",
       y="latitude",
       color="Fire Risk (%)")+
  theme(legend.position = "top",
        axis.title = element_text(size = 14, face = "bold"),        # Axis titles
        axis.text = element_text(size = 11, face = "bold"),         # Axis tick labels
        strip.text = element_text(size = 14, face = "bold"))        # Facet labels

ggsave(plot = fr.map, 'figures/map_fire.tiff', width = 10, height=6)







####MULTIPLE VARIABLES=======================================

#==========high harvest map and class histograms==================================

hi= filter(df_sf, harvest_quantile==3)

#high harvest class
hi.harv.map = ggplot()+
  geom_polygon(data = us, aes(x = long, y = lat, group = group),
               fill = "white", color = "black", linewidth = 0.3) +
  geom_sf(data=hi, aes(color=log.harv),alpha=0.01) +
  scale_color_gradientn(colours=pal, limits = logharv_range)+
  #scale_color_manual(values = c("High Risk" = "#800080", "Low Risk" = "#CCCCCC")) +
  coord_sf()+
  #facet_wrap(~Region)+
  theme_bw()+
  labs(x="longitude",
       y="latitude",
       color="Log(Harvest+1) (km/km2)")+
  theme(legend.position = "top",
        axis.title = element_text(size = 14, face = "bold"),        # Axis titles
        axis.text = element_text(size = 11, face = "bold"),         # Axis tick labels
        strip.text = element_text(size = 14, face = "bold"))        # Facet labels


ggsave(plot = hi.harv.map, 'figures/map_hiharv.tiff', width = 10, height=6)


# subset data that is high harvest, and low or high risk (of either category)
df = data.cl
# df %<>%   filter(harvest_quantile == 3,
#                 fl_class %in% c(1, 3) | fr_class %in% c(-1, -3))

# subset data to only include high harvest
df %<>%  filter(harvest_quantile == 3)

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

df_sf2 <- st_as_sf(df, coords = c("longitude", "latitude"), crs = 4326)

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

ggsave(plot = harv_bar_withlegend, 'figures/harvest_hist_byclass.tiff', width = 12, height=6)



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
  labs( x = expression("log(Harvest+1) (kg/km"^2*")"),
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





#=====BIVARIATE MAPS================================================

# biscale predefined palettes include "DkBlue", "GrPink", "PinkGr", etc.

####FLOOD (x) v. FIRE (y)====================

# blue v orange

# #test on subset
# me = us %>% filter(region == "maine")
# me.df = df_sf %>% filter(State == "Maine")
# 
# str(me.df)
# 
# table(me.df$bi_fl_fr)
# sum(is.na(me.df$bi_fl_fr))
# 
# st_geometry_type(me.df)
# st_is_empty(me.df)
# 
# fl_fr_map <- ggplot() +
#   geom_polygon(data = me, aes(x = long, y = lat, group = group),
#                fill = "white", color = "black", linewidth = 0.3) +
#   geom_sf(data=me.df, mapping = aes(color=bi_fl_fr),alpha=0.1, show.legend=F) +
#   bi_scale_color(pal = "BlueOr", dim = 3) +
#   bi_theme()

fl_fr_map <- ggplot()+
  # geom_polygon(data = us, aes(x = long, y = lat, group = group),
  #              fill = "white", color = "black", linewidth = 0.3) +
  geom_sf(data = regions_sf, fill = NA, color = "black", linewidth = 0.7)+
  geom_sf(data=df_sf, mapping = aes(color=bi_fl_fr),alpha=0.1, show.legend=F) +
  bi_scale_color(pal = "BlueOr", dim = 3, flip_axes=T) +
  labs(x="",y="")+
  bi_theme()

legend.flfr <- bi_legend(pal = "BlueOr", dim = 3,
                    xlab = "Higher Flood Risk",
                    ylab = "Higher Fire Risk",
                    size = 10,
                    flip_axes=T) # Ensure size is set

# save legend and map separately - to hard to size and orient
ggsave(plot = legend.flfr, 'figures/flood_fire_legend.png', width = 4, height=4)
ggsave(plot = fl_fr_map, 'figures/flood_fire_bimap.png', width = 10, height=8)


# # Combine the map and legend
# final_map <- ggdraw() +
#   draw_plot(fl_fr_map, 0, 0, 1, 1) +
#   draw_plot(legend, x=0.75, y=0.2, width=0.2, height=0.2)  # Adjust legend position and size 

####FLOOD (x) v. HARVEST (y)====================

# create custom palette - blue (x) vs purple (y)
flood_harv_pal <- c(
  "1-1" = "#d3d3d3", # low x, low y
  "2-1" = "#7EBBD2",
  "3-1" = "#18b5d9", # high x, low y
  "1-2" = "#C098B9",
  "2-2" = "#898EAD", # medium x, medium y
  "3-2" = "#518CA6",
  "1-3" = "#A65899", # low x, high y
  "2-3" = "#7C5592",
  "3-3" = "#444D87" # high x, high y
)



fl_hv_map <- ggplot() +
  # geom_polygon(data = us, aes(x = long, y = lat, group = group),
  #              fill = "white", color = "black", linewidth = 0.3) +
  geom_sf(data = regions_sf, fill = NA, color = "black", linewidth = 0.7)+
  geom_sf(data=df_sf, mapping = aes(color=bi_fl_hv),alpha=0.1, show.legend=F) +
  bi_scale_color(pal = flood_harv_pal, dim = 3, flip_axes=F) +
  labs(x = NULL, y = NULL)+
  bi_theme()

legend.flhv <- bi_legend(pal = flood_harv_pal, dim = 3,
                         xlab = "Higher Flood Risk",
                         ylab = "Higher Fisheries Harvest",
                         size = 10,
                         flip_axes=F) 

# save legend and map separately - to hard to size and orient
ggsave(plot = legend.flhv, 'figures/flood_harvest_legend.png', width = 4, height=4)
ggsave(plot = fl_hv_map, 'figures/flood_harvest_bimap.png', width = 10, height=8)


####FIRE (x) v. HARVEST (y)====================

# orange v purple

fr_hv_map <- ggplot() +
  # geom_polygon(data = us, aes(x = long, y = lat, group = group),
  #              fill = "white", color = "black", linewidth = 0.3) +
  geom_sf(data = regions_sf, fill = NA, color = "black", linewidth = 0.7)+
  geom_sf(data=df_sf, mapping = aes(color=bi_fr_hv),alpha=0.1, show.legend=F) +
  bi_scale_color(pal = "PurpleOr", dim = 3, flip_axes=F) +
  labs(x = NULL, y = NULL)+
  bi_theme()


legend.frhv <- bi_legend(pal = "PurpleOr", dim = 3,
                    xlab = "Higher Fire Risk",
                    ylab = "Higher Fisheries Harvest",
                    size = 10,
                    flip_axes=F) 

# save legend and map separately - to hard to size and orient
ggsave(plot = legend.frhv, 'figures/fire_harvest_legend.png', width = 4, height=4)
ggsave(plot = fr_hv_map, 'figures/fire_harvest_bimap.png', width = 10, height=8)


#======subset high harvest only==============================

df_sf_hi = df_sf %>% filter(harvest_quantile == 3)


####FLOOD (x) v. FIRE (y)===HIGH HARVEST, HIGH RISK=================

# subset high risk (3-3, 1-3, 3-1, 1-1)
risk.sub = c("1-1","1-3","3-1","3-3")
df_sf_hi %<>% filter(bi_fl_fr %in% risk.sub)


# blue v orange
fl_fr_map_hi <- ggplot() +
  # geom_polygon(data = us, aes(x = long, y = lat, group = group),
  #              fill = "white", color = "black", linewidth = 0.3) +
  geom_sf(data = regions_sf, fill = NA, color = "black", linewidth = 0.7)+
  geom_sf(data=df_sf_hi, mapping = aes(color=bi_fl_fr),alpha=0.1, show.legend=F) +
  bi_scale_color(pal = "BlueOr", dim = 3, flip_axes=T) +
  labs(x="",y="")+
  bi_theme()

legend.flfr <- bi_legend(pal = "BlueOr", dim = 3,
                         xlab = "Higher Flood Risk",
                         ylab = "Higher Fire Risk",
                         size = 10,
                         flip_axes=T) # Ensure size is set

# save legend and map separately - to hard to size and orient
ggsave(plot = legend.flfr, 'figures/flood_fire_legend.tiff', width = 4, height=4)
ggsave(plot = fl_fr_map_hi, 'figures/flood_fire_bimap_hiharv.png', width = 10, height=8)

range(df_sf_hi$log.harv)


#============Counts in each category - bubble plot=====================

# Reverse harvest_quantile order by setting factor levels before plotting
fl_fr_sum$harvest_quantile <- factor(
  fl_fr_sum$harvest_quantile,
  levels = rev(sort(unique(fl_fr_sum$harvest_quantile)))
)

# bubble chart of flood and fire, with harvest, faceted by region

#rename harvest_quantile levels "1", "2", "3" to custom labels
harvest_labels <- c(
  "1" = "Low Harvest",
  "2" = "Medium Harvest",
  "3" = "High Harvest"
)



fl_fr_hv_reg = ggplot(fl_fr_sum, aes(x = flood, y = fire)) +
  #geom_tile(color = "white") +                        # tiles with white borders
  geom_point(aes(size=count, color=fl_fr))+
  facet_grid(harvest_quantile ~ Region, labeller = labeller(harvest_quantile = harvest_labels)) +  # columns = regions
  #facet_wrap( ~ Region, ncol = length(unique(fl_fr_sum$Region))) +  # columns = regions
  #scale_fill_gradient(low = "white", high = "steelblue") +            # color gradient by count
  scale_color_manual(values=c("#d3d3d3","#7ebbd2","#169dd0","#d8a386","#819185","#167984","#dd6a29","#845e29","#174f28"),
                     breaks= c("1-1","2-1","3-1","1-2","2-2","3-2","1-3","2-3","3-3"),
                     guide="none")+  # Customize colors
  labs(
    x = "Flood Risk Quantile",
    y = "Fire Risk Quantile",
    size = "Count of Lakes",
    color="") +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text = element_text(face = "bold", size = 9),
    axis.title = element_text(face = "bold", size = 14),
    legend.title = element_text(face = "bold"),
    legend.position = "top")

ggsave(plot = fl_fr_hv_reg, 'figures/flood_fire_harv_bubble.png', width = 11, height=5)



# OTHER CHART OPTIONS - bubble, alluvial, heatmap===================

# Replace risk_variable with either your flood risk or fire risk categorical variable name in your dataset
fl_fr_sum <- data.cl %>%
  group_by(Region, harvest_quantile, bi_fl_fr) %>%
  summarise(count = n(), .groups = "drop") %>% 
  separate(col = bi_fl_fr,
          into = c("flood", "fire"),
          sep = "-")

fl_fr_sum$fl_fr = paste(fl_fr_sum$flood, fl_fr_sum$fire, sep="-")

# Get hex color values for the "BlueOr" palette with 3x3 classes
blueor_hex_codes <- bi_pal(pal = "BlueOr", dim = 3, preview = F,flip_axes = T)

print(blueor_hex_codes)

# bubble plot - On a grid of categories (regions on one axis, harvest classes on another), plot bubbles where size encodes count.
#Use color to represent flood or fire risk categories.

ggplot(fl_fr_sum, aes(x = Region, y = as.factor(harvest_quantile))) +
  geom_jitter(
    aes(size = count, color = bi_fl_fr),
    width = 0.25,      # Amount of jitter to apply on x-axis (Region). Adjust as needed.
    height = 0.15,     # Amount of jitter on y-axis (Harvest). Adjust as needed.
    alpha = 0.8)+        # Optional: Set alpha transparency to further reduce overplotting
  #geom_point(aes(size = count, color = bi_fl_fr), ) +
  scale_size_continuous(range = c(2, 10)) +  # Adjust min and max bubble sizes
  scale_color_manual(values = c("#d3d3d3","#d8a386","#dd6a29","#7ebbd2","#819185","#845e29","#169dd0","#167984","#174f28"),
                     breaks= c("1-1","2-1","3-1","1-2","2-2","3-2","1-3","2-3","3-3"))+  # Customize colors
  labs(
    x = "Region",
    y = "Harvest Class",
    size = "Count",
    color = "Flood-Fire Risk"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(face = "bold", size = 14),
    axis.text = element_text(size = 12),
    legend.position = "right"
  )

# Table: count of lakes in each category - high harvest vs risks 
#table(df_sf_hi$Region, df_sf_hi$bi_fl_fr)
table(df_sf$Region, df_sf$harvest_quantile)


#ALLUVIAL plot of harvest, flood, fire categories
ggplot(fl_fr_sum,
       aes(axis1 = Region,
           axis2 = as.factor(harvest_quantile),
           axis3 = as.factor(bi_fl_fr),
           y = count)) +
  geom_alluvium(aes(fill = as.factor(harvest_quantile)), width = 1/12) +
  geom_stratum(width = 1/12, fill = "grey", color = "black") +
  geom_text(stat = "stratum", aes(label = after_stat(stratum)), size = 3) +
  scale_fill_manual(values = c("1" = "#1b9e77", "2" = "#d95f02", "3" = "#7570b3"))+ # example harvest colors
  theme_bw() +
  labs(
    x = "",
    y = "Count",
    fill = "Harvest Quantile"
  ) +
  theme(
    axis.title = element_text(size = 14, face = "bold"),
    axis.text = element_text(size = 11, face = "bold"),
    legend.position = "top"
  )

# bar plot of harvest, colored by flood-fire categories, faceted by region
ggplot(
  fl_fr_sum,
  aes(x = as.factor(harvest_quantile),
      y = count,
      fill = as.factor(bi_fl_fr),
      group = bi_fl_fr)) +
  geom_bar(
    position = position_dodge(preserve = "single"),
    stat = "identity") +
  scale_fill_manual(values = c("#d3d3d3","#d8a386","#dd6a29","#7ebbd2","#819185","#845e29","#169dd0","#167984","#174f28"),
                      breaks= c("1-1","2-1","3-1","1-2","2-2","3-2","1-3","2-3","3-3"))+  # Customize colors
  facet_wrap(~Region) +
  labs(
    x = "Harvest Category",
    y = "Count",
    fill = "Risk") +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top")


# heat map of harvest by region, colored by flood-fire categories

ggplot(fl_fr_sum, aes(x = as.factor(flood), y = as.factor(fire), fill = count)) +
  geom_tile(color = "white") +
  facet_wrap(~Region)+
  #facet_grid(flood ~ fire) +
  #scale_fill_gradient(low = "white", high = "#2b8cbe") +
  #labs(x = "Region", y = "Harvest Quantile", fill = "Count") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))









#=====OLD - high harvest vs flood and fire risk classes=============================

# all classes
class.map = ggplot()+
  geom_polygon(data = us, aes(x = long, y = lat, group = group),
               fill = "white", color = "black", linewidth = 0.3) +
  geom_sf(data=df_sf2, aes(color=class),alpha=0.1)
  scale_color_manual(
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


ggsave(plot = class.map, 'figures/map_classes_all.tiff', width = 10, height=6)



# create map of high and low risk with high harv 
# subset only high and low risk for map
df.sub = df
df.sub %<>% filter(class == "High Risk" | class == "Low Risk")

hi.lo.map = ggplot()+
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







