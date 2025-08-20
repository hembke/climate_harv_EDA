## Clear workspace and console
rm(list=ls()); cat("\014")

# Load required packages
library(magrittr)
library(tidyverse) 
library(patchwork)
library(sp)
library(sf)
library(maps)
library(ggthemes)
library(wesanderson)
library(biscale)
library(cowplot)
library(cartogram)

# This code generates figures for the creelcat harvest-climate risk manuscript

#===DATA CLEANING=================================

# load data
load("data/results/nhd_tracts_FULLDF.Rdata")

data = final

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


# create data classes
data.cl = data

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
regions_sf_org <- st_read("data/raw/NCA_reg_shape/NCA_Regions.shp") 
regions_sf_org %<>% select(c("RegionName","geometry")) %>%
  rename(Region = RegionName)
regions_sf_org$Region[regions_sf_org$Region == "Northern Great Plains"] = "Northern Plains"

# join regions to regional summaries
regions_sf = left_join(regions_sf_org, reg_sum, by="Region")
regions_sf_hi = left_join(regions_sf_org, reg_sum_hi, by="Region")


#=========FIGURES================================================

#FIG1A -- cartogram scaled by number of lakes per region========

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


# Fig 1B - map of harvest=====================================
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


# Fig 2 - harvest density distribution=====================================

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


# Fig 3 - flood and fire map=========================================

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


# Fig 4 - flood and harvest map=========================================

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



# Fig 5 - fire and harvest map=========================================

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



# Fig 6 - flood and fire by harvest boxplots=========================================

# box plot of flood risk by region
bp.fl = ggplot(df_sf, aes(
  x = Region,
  y = fl_mn * 100,                       # flood risk in percent
  fill = as.factor(harvest_quantile),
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

ggsave(plot = bp.fl, 'figures/boxplot_flood.png', width = 8, height=8)


# box plot of fire risk by region, map of fire risk
bp.fr = ggplot(df_sf, aes(
  x = Region,
  y = fr_mn * 100,                       # flood risk in percent
  fill = as.factor(harvest_quantile),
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

ggsave(plot = bp.fr, 'figures/boxplot_fire.png', width = 8, height=8)



# Table 1 - summary stats by region, pie charts, bar plots=======================

# PIE CHARTS for % high harvest lakes by region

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



##BAR PLOTS
#ALL LAKES
# create regional bar plots of percent in each category - all lakes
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


# HIGH HARVEST LAKES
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



#FIG 8 - hotspots map - high harv, flood fire risk======================

#subset high harvest lakes
df_sf_hi = df_sf %>% filter(harvest_quantile == 3)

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
ggsave(plot = legend.flfr, 'figures/flood_fire_legend.png', width = 4, height=4)
ggsave(plot = fl_fr_map_hi, 'figures/flood_fire_bimap_hiharv.png', width = 10, height=8)


#FIG 9 - species harvest by thermal guild======================

# load creelcat species harvested data 
data = read.csv('data/raw/FishData.csv')

# select data on harvested fish only
data %<>% filter(Harvest > 0) %>%
  select(Survey_ID, Taxa, Taxa_Class, Harvest, Harvested_Percent, Harvest_Per_Acre)

# filter out grouped 'Taxa = ALL' harvest estimates
data %<>% filter(Taxa != "All")

df <- separate(
  data = data,
  col = Survey_ID,
  into = c("StateAbr", "Num", "Year", "Letter"),
  sep = "_"
)

# assign regions
reg = read.csv('data/raw/NCA_regions.csv')

df = left_join(df, reg, by="StateAbr")

# remove states that don't have regions (not in CONUS)
df %<>% filter(!is.na(NCA.Region))
df.sum = df

# summarize data by state, year, taxa - look at patterns 
df.sum %<>% filter(Taxa_Class == "Genus") %>%
  group_by(StateAbr, State, NCA.Region, Taxa, Taxa_Class) %>%
  summarize(total.harv = sum(Harvest))

# summarize top species harvested by region
df.sum.reg = df.sum
df.sum.reg %<>% group_by(NCA.Region, Taxa, Taxa_Class) %>%
  summarize(tot.harv = sum(total.harv))

# summarize total harvest by region to standardize species harvest
tot = df.sum.reg
tot %<>% group_by(NCA.Region) %>%
  summarize(reg.tot = sum(tot.harv))

# join totals to species
sum.reg = left_join(df.sum.reg, tot, by="NCA.Region")
sum.reg %<>% summarize(per.tot = (tot.harv/reg.tot)*100)

# select only top 10 genus per region
top_taxa <- sum.reg %>%
  group_by(NCA.Region) %>%
  arrange(desc(per.tot)) %>%
  slice_head(n = 10)

# save these data to link to thermal guilds - do manually, then reload
#write.csv(top_taxa, file='data/prepped/top_taxa_harv.csv', row.names=F)

#load in thermal guild info
gd = read.csv('data/results/top_taxa_harv_Therm.csv')

# join top harv and thermal guild
harv_gd = left_join(top_taxa, gd, by="Taxa")

harv_gd %<>%
  mutate(Thermal.Guild.num = case_when(
    Thermal.Guild == "cold" ~ 1,
    Thermal.Guild == "cool" ~ 2,
    Thermal.Guild == "warm" ~ 3))

harv_gd %<>%
  mutate(Taxa = fct_reorder(Taxa, desc(Thermal.Guild.num)))

pal <- wes_palette("Zissou1", 100, type = "continuous")

# visualize genus patterns by region
sp.harv =ggplot(harv_gd, aes(NCA.Region, fct_reorder(Taxa, desc(Thermal.Guild.num)), fill=per.tot))+
  geom_tile(color="grey",lwd=0.5)+
  scale_fill_gradientn(colours=pal)+
  labs(x="Region", y="", fill="Harvest (%)")+
  theme_bw()+
  theme(legend.position = "top",
        #legend.background = element_rect(fill = "white", color = "grey80"),
        #legend.box.background = element_rect(color = "black"),
        legend.title = element_text(size=14, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1, size=11, face="bold"),
        axis.title = element_text(size = 14, face = "bold"),        # Axis titles
        axis.text.y = element_text(size = 11, face = "bold"),         # Axis tick labels
        legend.text = element_text(size = 13))                       # Legend 

ggsave('figures/species_harvest.png', width=12, height=10)  




