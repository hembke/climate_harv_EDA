## Clear workspace and console
rm(list=ls()); cat("\014")

# Load required packages
library(plyr); library(dplyr); library(magrittr); library(ggplot2)
library(tidyr)

################################

# load creelcat species harvested data 
# want to identify top species harvested by NCA region - link to thermal guild

data = read.csv('data/FishData.csv')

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
reg = read.csv('data/NCA_regions.csv')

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

# visualize these genus patterns by region
ggplot(sum.reg, aes(per.tot, Taxa))+
  geom_col()+
  facet_wrap(~NCA.Region, scales="free")

# select only top 10 genus per region
top_taxa <- sum.reg %>%
  group_by(NCA.Region) %>%
  arrange(desc(per.tot)) %>%
  slice_head(n = 10)


# save these data to link to thermal guilds - do manually, then reload
#write.csv(top_taxa, file='data/top_taxa_harv.csv', row.names=F)

#load in thermal guild info
gd = read.csv('data/top_taxa_harv_Therm.csv')

# join top harv and thermal guild
harv_gd = left_join(top_taxa, gd, by="Taxa")


# species harvest plot
library(wesanderson)
library(forcats)

#harv_gd$Taxa <- fct_rev(harv_gd$Taxa)

harv_gd %<>%
  mutate(Thermal.Guild.num = case_when(
    Thermal.Guild == "cold" ~ 1,
    Thermal.Guild == "cool" ~ 2,
    Thermal.Guild == "warm" ~ 3))

harv_gd %<>%
  mutate(Taxa = fct_reorder(Taxa, desc(Thermal.Guild.num)))

pal <- wes_palette("Zissou1", 100, type = "continuous")

# visualize these genus patterns by region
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

ggsave('figures/species_harvest.tiff', width=12, height=10)  




