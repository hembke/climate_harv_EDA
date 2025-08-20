## Clear workspace and console
rm(list=ls()); cat("\014")


library(nhdR)
library(dplyr)

# These datasets can take up a lot of memory - structured into regions
# In practice, this data extraction was done in smaller steps to avoid crashing R
# However, the code is presented here to complete extraction in one step for simplicity


# subset fcodes of interest
fcodes.keep = c("39004", "39009", "39010","39011", "39012", "43600")

#NORTHEAST===============================================

nh_nhd<-nhd_load(c("NH"),c("NHDWaterbody"))
nh_nhd_sub<-data.frame(perm_id=nh_nhd$permanent_identifier, area=nh_nhd$areasqkm, fcode=nh_nhd$fcode, geom=nh_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

me_nhd<-nhd_load(c("ME"),c("NHDWaterbody"))
me_nhd_sub<-data.frame(perm_id =me_nhd$permanent_identifier, area=me_nhd$areasqkm, fcode=me_nhd$fcode, geom=me_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

cn_nhd<-nhd_load(c("CT"),c("NHDWaterbody"))
cn_nhd_sub<-data.frame(perm_id =cn_nhd$permanent_identifier, area=cn_nhd$areasqkm, fcode=cn_nhd$fcode, geom=cn_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

ma_nhd<-nhd_load(c("MA"),c("NHDWaterbody"))
ma_nhd_sub<-data.frame(perm_id =ma_nhd$permanent_identifier, area=ma_nhd$areasqkm, fcode=ma_nhd$fcode, geom=ma_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

vt_nhd<-nhd_load(c("VT"),c("NHDWaterbody"))
vt_nhd_sub<-data.frame(perm_id =vt_nhd$permanent_identifier, area=vt_nhd$areasqkm, fcode=vt_nhd$fcode, geom=vt_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

ny_nhd<-nhd_load(c("NY"),c("NHDWaterbody"))
ny_nhd_sub<-data.frame(perm_id =ny_nhd$permanent_identifier, area=ny_nhd$areasqkm, fcode=ny_nhd$fcode, geom=ny_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

pa_nhd<-nhd_load(c("PA"),c("NHDWaterbody"))
pa_nhd_sub<-data.frame(perm_id =pa_nhd$permanent_identifier, area=pa_nhd$areasqkm, fcode=pa_nhd$fcode, geom=pa_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

ri_nhd<-nhd_load(c("RI"),c("NHDWaterbody"))
ri_nhd_sub<-data.frame(perm_id =ri_nhd$permanent_identifier, area=ri_nhd$areasqkm, fcode=ri_nhd$fcode, geom=ri_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

nj_nhd<-nhd_load(c("NJ"),c("NHDWaterbody"))
nj_nhd_sub<-data.frame(perm_id =nj_nhd$permanent_identifier, area=nj_nhd$areasqkm, fcode=nj_nhd$fcode, geom=nj_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

wv_nhd<-nhd_load(c("WV"),c("NHDWaterbody"))
wv_nhd_sub<-data.frame(perm_id =wv_nhd$permanent_identifier, area=wv_nhd$areasqkm, fcode=wv_nhd$fcode, geom=wv_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

md_nhd<-nhd_load(c("MD"),c("NHDWaterbody"))
md_nhd_sub<-data.frame(perm_id =md_nhd$permanent_identifier, area=md_nhd$areasqkm, fcode=md_nhd$fcode, geom=md_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

de_nhd<-nhd_load(c("DE"),c("NHDWaterbody"))
de_nhd_sub<-data.frame(perm_id =de_nhd$permanent_identifier, area=de_nhd$areasqkm, fcode=de_nhd$fcode, geom=de_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

# save northeast 
ne_nhd<-list(
  ct_nhd = cn_nhd_sub, #connecticut
  ma_nhd = ma_nhd_sub, #massachussettes
  vt_nhd = vt_nhd_sub, #vermont
  nh_nhd = nh_nhd_sub, #new hampshire
  me_nhd = me_nhd_sub, #maine
  ny_nhd = ny_nhd_sub, #new york
  pa_nhd = pa_nhd_sub, #pennsylvania 
  ri_nhd = ri_nhd_sub, #rhode island
  nj_nhd = nj_nhd_sub, #new jersey
  wv_nhd = wv_nhd_sub, #west virginia
  md_nhd = md_nhd_sub, #maryland
  de_nhd = de_nhd_sub #delaware
)

#Northeast
ne_nhd$ct_nhd$istate<-1
ne_nhd$ct_nhd$state<-"Connecticut"

ne_nhd$ma_nhd$istate<-1
ne_nhd$ma_nhd$state<-"Massachusetts"

ne_nhd$vt_nhd$istate<-1
ne_nhd$vt_nhd$state<-"Vermont"

ne_nhd$nh_nhd$istate<-1
ne_nhd$nh_nhd$state<-"New Hampshire"

ne_nhd$me_nhd$istate<-1
ne_nhd$me_nhd$state<-"Maine"

ne_nhd$ny_nhd$istate<-1
ne_nhd$ny_nhd$state<-"New York"

ne_nhd$pa_nhd$istate<-1
ne_nhd$pa_nhd$state<-"Pennsylvania"

ne_nhd$ri_nhd$istate<-1
ne_nhd$ri_nhd$state<-"Rhode Island"

ne_nhd$nj_nhd$istate<-1
ne_nhd$nj_nhd$state<-"New Jersey"

ne_nhd$wv_nhd$istate<-1
ne_nhd$wv_nhd$state<-"West Virginia"

ne_nhd$md_nhd$istate<-1
ne_nhd$md_nhd$state<-"Maryland"

ne_nhd$de_nhd$istate<-1
ne_nhd$de_nhd$state<-"Delaware"

save(ne_nhd, file="data/raw/nhd_regions/northeast_nhd.RData")


#midwest====================================================================

mi_nhd<-nhd_load(c("MI"),c("NHDWaterbody"))
mi_nhd_sub<-data.frame(perm_id =mi_nhd$permanent_identifier, area=mi_nhd$areasqkm, fcode=mi_nhd$fcode, geom=mi_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

mn_nhd<-nhd_load(c("MN"),c("NHDWaterbody"))
mn_nhd_sub<-data.frame(perm_id =mn_nhd$permanent_identifier, area=mn_nhd$areasqkm, fcode=mn_nhd$fcode, geom=mn_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

wisc_nhd<-nhd_load(c("WI"),c("NHDWaterbody"))
wisc_nhd_sub<-data.frame(perm_id =wisc_nhd$permanent_identifier, area=wisc_nhd$areasqkm, fcode=wisc_nhd$fcode, geom=wisc_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

oh_nhd<-nhd_load(c("OH"),c("NHDWaterbody"))
oh_nhd_sub<-data.frame(perm_id =oh_nhd$permanent_identifier, area=oh_nhd$areasqkm, fcode=oh_nhd$fcode, geom=oh_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

in_nhd<-nhd_load(c("IN"),c("NHDWaterbody"))
in_nhd_sub<-data.frame(perm_id =in_nhd$permanent_identifier, area=in_nhd$areasqkm, fcode=in_nhd$fcode, geom=in_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

il_nhd<-nhd_load(c("IL"),c("NHDWaterbody"))
il_nhd_sub<-data.frame(perm_id =il_nhd$permanent_identifier, area=il_nhd$areasqkm, fcode=il_nhd$fcode, geom=il_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

ia_nhd<-nhd_load(c("IA"),c("NHDWaterbody"))
ia_nhd_sub<-data.frame(perm_id =ia_nhd$permanent_identifier, area=ia_nhd$areasqkm, fcode=ia_nhd$fcode, geom=ia_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

mo_nhd<-nhd_load(c("MO"),c("NHDWaterbody"))
mo_nhd_sub<-data.frame(perm_id =mo_nhd$permanent_identifier, area=mo_nhd$areasqkm, fcode=mo_nhd$fcode, geom=mo_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)


mw_nhd<-list(
  #midwest
  mi_nhd = mi_nhd_sub, #michigan
  mn_nhd = mn_nhd_sub, #minnesota
  wisc_nhd = wisc_nhd_sub, #wisconsin
  oh_nhd = oh_nhd_sub, # ohio
  in_nhd = in_nhd_sub, #indiana
  il_nhd = il_nhd_sub, #illinois
  ia_nhd = ia_nhd_sub, #iowa
  mo_nhd = mo_nhd_sub #missouri
)


#Midwest
mw_nhd$mn_nhd$istate<-0
mw_nhd$mn_nhd$state<-"Minnesota"

mw_nhd$mi_nhd$istate<-0
mw_nhd$mi_nhd$state<-"Michigan"

mw_nhd$wisc_nhd$istate<-0
mw_nhd$wisc_nhd$state<-"Wisconsin"

mw_nhd$oh_nhd$istate<-0
mw_nhd$oh_nhd$state<-"Ohio"

mw_nhd$in_nhd$istate<-0
mw_nhd$in_nhd$state<-"Indiana"

mw_nhd$ia_nhd$istate<-0
mw_nhd$ia_nhd$state<-"Iowa"

mw_nhd$mo_nhd$istate<-0
mw_nhd$mo_nhd$state<-"Missouri"

mw_nhd$il_nhd$istate<-0
mw_nhd$il_nhd$state<-"Illinois"


save(mw_nhd, file="data/raw/nhd_regions/midwest_nhd.RData")

#northern great plains============================================

mt_nhd<-nhd_load(c("MT"),c("NHDWaterbody"))
mt_nhd_sub<-data.frame(perm_id =mt_nhd$permanent_identifier, area=mt_nhd$areasqkm, fcode=mt_nhd$fcode, geom=mt_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

nd_nhd<-nhd_load(c("ND"),c("NHDWaterbody"))
nd_nhd_sub<-data.frame(perm_id =nd_nhd$permanent_identifier, area=nd_nhd$areasqkm, fcode=nd_nhd$fcode, geom=nd_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

sd_nhd<-nhd_load(c("SD"),c("NHDWaterbody"))
sd_nhd_sub<-data.frame(perm_id =sd_nhd$permanent_identifier, area=sd_nhd$areasqkm, fcode=sd_nhd$fcode, geom=sd_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

wy_nhd<-nhd_load(c("WY"),c("NHDWaterbody"))
wy_nhd_sub<-data.frame(perm_id =wy_nhd$permanent_identifier, area=wy_nhd$areasqkm, fcode=wy_nhd$fcode, geom=wy_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

neb_nhd<-nhd_load(c("NE"),c("NHDWaterbody"))
neb_nhd_sub<-data.frame(perm_id=neb_nhd$permanent_identifier, area=neb_nhd$areasqkm, fcode=neb_nhd$fcode, geom=neb_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)


ngp_nhd<-list(
  #northern great plains
  neb_nhd = neb_nhd_sub, #nebraska
  nd_nhd = nd_nhd_sub, #north dakota
  sd_nhd = sd_nhd_sub, #south dakota
  wy_nhd = wy_nhd_sub, #wyoming
  mt_nhd = mt_nhd_sub #montana
)


#Northern GP
ngp_nhd$neb_nhd$istate<-2
ngp_nhd$neb_nhd$state<-"Nebraska"

ngp_nhd$nd_nhd$istate<-2
ngp_nhd$nd_nhd$state<-"North Dakota"

ngp_nhd$sd_nhd$istate<-2
ngp_nhd$sd_nhd$state<-"South Dakota"

ngp_nhd$wy_nhd$istate<-2
ngp_nhd$wy_nhd$state<-"Wyoming"

ngp_nhd$mt_nhd$istate<-2
ngp_nhd$mt_nhd$state<-"Montana"


save(ngp_nhd, file="data/raw/nhd_regions/ngp_nhd.RData")


#southern great plains==============================================

ok_nhd<-nhd_load(c("OK"),c("NHDWaterbody"))
ok_nhd_sub<-data.frame(perm_id =ok_nhd$permanent_identifier, area=ok_nhd$areasqkm, fcode=ok_nhd$fcode, geom=ok_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

tx_nhd<-nhd_load(c("TX"),c("NHDWaterbody"))
tx_nhd_sub<-data.frame(perm_id =tx_nhd$permanent_identifier, area=tx_nhd$areasqkm, fcode=tx_nhd$fcode, geom=tx_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

ks_nhd<-nhd_load(c("KS"),c("NHDWaterbody"))
ks_nhd_sub<-data.frame(perm_id =ks_nhd$permanent_identifier, area=ks_nhd$areasqkm, fcode=ks_nhd$fcode, geom=ks_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)


sgp_nhd<-list(
  #southern great plains
  tx_nhd = tx_nhd_sub, #texas
  ks_nhd = ks_nhd_sub, #kansas
  ok_nhd = ok_nhd_sub #oklahoma
)

#Southern GP
sgp_nhd$ks_nhd$istate<-5
sgp_nhd$ks_nhd$state<-"Kansas"

sgp_nhd$tx_nhd$istate<-5
sgp_nhd$tx_nhd$state<-"Texas"

sgp_nhd$ok_nhd$istate<-5
sgp_nhd$ok_nhd$state<-"Oklahoma"


save(sgp_nhd, file="data/raw/nhd_regions/sgp_nhd.RData")


#southeast=========================================================

nc_nhd<-nhd_load(c("NC"),c("NHDWaterbody"))
nc_nhd_sub<-data.frame(perm_id =nc_nhd$permanent_identifier, area=nc_nhd$areasqkm, fcode=nc_nhd$fcode, geom=nc_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

va_nhd<-nhd_load(c("VA"),c("NHDWaterbody"))
va_nhd_sub<-data.frame(perm_id =va_nhd$permanent_identifier, area=va_nhd$areasqkm, fcode=va_nhd$fcode, geom=va_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

ga_nhd<-nhd_load(c("GA"),c("NHDWaterbody"))
ga_nhd_sub<-data.frame(perm_id =ga_nhd$permanent_identifier, area=ga_nhd$areasqkm, fcode=ga_nhd$fcode, geom=ga_nhd$SHAPE) %>%
  filter(fcode %in% fcodes.keep)

al_nhd<-nhd_load(c("AL"),c("NHDWaterbody"))
al_nhd_sub<-data.frame(perm_id =al_nhd$permanent_identifier, area=al_nhd$areasqkm, fcode=al_nhd$fcode, geom=al_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

la_nhd<-nhd_load(c("LA"),c("NHDWaterbody"))
la_nhd_sub<-data.frame(perm_id =la_nhd$permanent_identifier, area=la_nhd$areasqkm, fcode=la_nhd$fcode, geom=la_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

ms_nhd<-nhd_load(c("MS"),c("NHDWaterbody"))
ms_nhd_sub<-data.frame(perm_id =ms_nhd$permanent_identifier, area=ms_nhd$areasqkm, fcode=ms_nhd$fcode, geom=ms_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

fl_nhd<-nhd_load(c("FL"),c("NHDWaterbody"))
fl_nhd_sub<-data.frame(perm_id =fl_nhd$permanent_identifier, area=fl_nhd$areasqkm, fcode=fl_nhd$fcode, geom=fl_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

ar_nhd<-nhd_load(c("AR"),c("NHDWaterbody"))
ar_nhd_sub<-data.frame(perm_id =ar_nhd$permanent_identifier, area=ar_nhd$areasqkm, fcode=ar_nhd$fcode, geom=ar_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

ky_nhd<-nhd_load(c("KY"),c("NHDWaterbody"))
ky_nhd_sub<-data.frame(perm_id =ky_nhd$permanent_identifier, area=ky_nhd$areasqkm, fcode=ky_nhd$fcode, geom=ky_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

tn_nhd<-nhd_load(c("TN"),c("NHDWaterbody"))
tn_nhd_sub<-data.frame(perm_id =tn_nhd$permanent_identifier, area=tn_nhd$areasqkm, fcode=tn_nhd$fcode, geom=tn_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

sc_nhd<-nhd_load(c("SC"),c("NHDWaterbody"))
sc_nhd_sub<-data.frame(perm_id =sc_nhd$permanent_identifier, area=sc_nhd$areasqkm, fcode=sc_nhd$fcode, geom=sc_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)


se_nhd<-list(
  #southeast
  ar_nhd = ar_nhd_sub, #arkansas
  fl_nhd = fl_nhd_sub, #florida
  ky_nhd = ky_nhd_sub, #kentucky
  tn_nhd = tn_nhd_sub, #tennessee
  sc_nhd = sc_nhd_sub, #south carolina
  nc_nhd = nc_nhd_sub, #north carolina
  va_nhd = va_nhd_sub, #virginia
  ga_nhd = ga_nhd_sub, #georgia
  al_nhd = al_nhd_sub, #alabama
  la_nhd = la_nhd_sub, #louisiana
  ms_nhd = ms_nhd_sub #mississippi
)


#Southeast
se_nhd$ar_nhd$istate<-3
se_nhd$ar_nhd$state<-"Arkansas"

se_nhd$fl_nhd$istate<-3
se_nhd$fl_nhd$state<-"Florida"

se_nhd$ky_nhd$istate<-3
se_nhd$ky_nhd$state<-"Kentucky"

se_nhd$tn_nhd$istate<-3
se_nhd$tn_nhd$state<-"Tennessee"

se_nhd$sc_nhd$istate<-3
se_nhd$sc_nhd$state<-"South Carolina"

se_nhd$nc_nhd$istate<-3
se_nhd$nc_nhd$state<-"North Carolina"

se_nhd$va_nhd$istate<-3
se_nhd$va_nhd$state<-"Virginia"

se_nhd$ga_nhd$istate<-3
se_nhd$ga_nhd$state<-"Georgia"

se_nhd$al_nhd$istate<-3
se_nhd$al_nhd$state<-"Alabama"

se_nhd$la_nhd$istate<-3
se_nhd$la_nhd$state<-"Louisiana"

se_nhd$ms_nhd$istate<-3
se_nhd$ms_nhd$state<-"Mississippi"

save(se_nhd, file="data/raw/nhd_regions/southeast_nhd.RData")


#southwest======================================================

ca_nhd<-nhd_load(c("CA"),c("NHDWaterbody"))
ca_nhd_sub<-data.frame(perm_id =ca_nhd$permanent_identifier, area=ca_nhd$areasqkm, fcode=ca_nhd$fcode, geom=ca_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

nv_nhd<-nhd_load(c("NV"),c("NHDWaterbody"))
nv_nhd_sub<-data.frame(perm_id =nv_nhd$permanent_identifier, area=nv_nhd$areasqkm, fcode=nv_nhd$fcode, geom=nv_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

az_nhd<-nhd_load(c("AZ"),c("NHDWaterbody"))
az_nhd_sub<-data.frame(perm_id =az_nhd$permanent_identifier, area=az_nhd$areasqkm, fcode=az_nhd$fcode, geom=az_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

nm_nhd<-nhd_load(c("NM"),c("NHDWaterbody"))
nm_nhd_sub<-data.frame(perm_id =nm_nhd$permanent_identifier, area=nm_nhd$areasqkm, fcode=nm_nhd$fcode, geom=nm_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

co_nhd<-nhd_load(c("CO"),c("NHDWaterbody"))
co_nhd_sub<-data.frame(perm_id =co_nhd$permanent_identifier, area=co_nhd$areasqkm, fcode=co_nhd$fcode, geom=co_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

ut_nhd<-nhd_load(c("UT"),c("NHDWaterbody"))
ut_nhd_sub<-data.frame(perm_id =ut_nhd$permanent_identifier, area=ut_nhd$areasqkm, fcode=ut_nhd$fcode, geom=ut_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)


sw_nhd = list(
  #southwest
  ut_nhd = ut_nhd_sub, #utah
  ca_nhd = ca_nhd_sub, #california
  nv_nhd = nv_nhd_sub, #nevada
  az_nhd = az_nhd_sub, #arizona
  nm_nhd = nm_nhd_sub, #new mexico
  co_nhd = co_nhd_sub #colorado
)

#Southwest
sw_nhd$ut_nhd$istate<-4
sw_nhd$ut_nhd$state<-"Utah"

sw_nhd$ca_nhd$istate<-4
sw_nhd$ca_nhd$state<-"California"

sw_nhd$nv_nhd$istate<-4
sw_nhd$nv_nhd$state<-"Nevada"

sw_nhd$az_nhd$istate<-4
sw_nhd$az_nhd$state<-"Arizona"

sw_nhd$nm_nhd$istate<-4
sw_nhd$nm_nhd$state<-"New Mexico"

sw_nhd$co_nhd$istate<-4
sw_nhd$co_nhd$state<-"Colorado"


save(sw_nhd, file="data/raw/nhd_regions/southwest_nhd.RData")

#northwest==============================================================

wa_nhd<-nhd_load(c("WA"),c("NHDWaterbody"))
wa_nhd_sub<-data.frame(perm_id =wa_nhd$permanent_identifier, area=wa_nhd$areasqkm, fcode=wa_nhd$fcode, geom=wa_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

or_nhd<-nhd_load(c("OR"),c("NHDWaterbody"))
or_nhd_sub<-data.frame(perm_id =or_nhd$permanent_identifier, area=or_nhd$areasqkm, fcode=or_nhd$fcode, geom=or_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

id_nhd<-nhd_load(c("ID"),c("NHDWaterbody"))
id_nhd_sub<-data.frame(perm_id =id_nhd$permanent_identifier, area=id_nhd$areasqkm, fcode=id_nhd$fcode, geom=id_nhd$SHAPE)%>%
  filter(fcode %in% fcodes.keep)

nw_nhd = list(
  #Northwest
  wa_nhd = wa_nhd_sub, #washington
  or_nhd = or_nhd_sub, #oregon
  id_nhd = id_nhd_sub #idaho
)


#northwest
nw_nhd$wa_nhd$istate<-6
nw_nhd$wa_nhd$state<-"Washington"

nw_nhd$or_nhd$istate<-6
nw_nhd$or_nhd$state<-"Oregon"

nw_nhd$id_nhd$istate<-6
nw_nhd$id_nhd$state<-"Idaho"

save(nw_nhd, file="data/raw/nhd_regions/northwest_nhd.RData")


#======SKIP==FULLJOIN================================

full_nhd<-list(
  #midwest
  mi_nhd = mi_nhd_sub, #michigan
  mn_nhd = mn_nhd_sub, #minnesota
  wisc_nhd = wisc_nhd_sub, #wisconsin
  oh_nhd = oh_nhd_sub, # ohio
  in_nhd = in_nhd_sub, #indiana
  il_nhd = il_nhd_sub, #illinois
  ia_nhd = ia_nhd_sub, #iowa
  mo_nhd = mo_nhd_sub, #missouri
  #northeast
  ct_nhd = cn_nhd_sub, #connecticut
  ma_nhd = ma_nhd_sub, #massachussettes
  vt_nhd = vt_nhd_sub, #vermont
  nh_nhd = nh_nhd_sub, #new hampshire
  me_nhd = me_nhd_sub, #maine
  ny_nhd = ny_nhd_sub, #new york
  pa_nhd = pa_nhd_sub, #pennsylvania 
  ri_nhd = ri_nhd_sub, #rhode island
  nj_nhd = nj_nhd_sub, #new jersey
  wv_nhd = wv_nhd_sub, #west virginia
  md_nhd = md_nhd_sub, #maryland
  de_nhd = de_nhd_sub, #delaware
  #northern great plains
  neb_nhd = neb_nhd_sub, #nebraska
  nd_nhd = nd_nhd_sub, #north dakota
  sd_nhd = sd_nhd_sub, #south dakota
  wy_nhd = wy_nhd_sub, #wyoming
  mt_nhd = mt_nhd_sub, #montana
  #southeast
  ar_nhd = ar_nhd_sub, #arkansas
  fl_nhd = fl_nhd_sub, #florida
  ky_nhd = ky_nhd_sub, #kentucky
  tn_nhd = tn_nhd_sub, #tennessee
  sc_nhd = sc_nhd_sub, #south carolina
  nc_nhd = nc_nhd_sub, #north carolina
  va_nhd = va_nhd_sub, #virginia
  ga_nhd = ga_nhd_sub, #georgia
  al_nhd = al_nhd_sub, #alabama
  la_nhd = la_nhd_sub, #louisiana
  ms_nhd = ms_nhd_sub, #mississippi
  #southwest
  ut_nhd = ut_nhd_sub, #utah
  ca_nhd = ca_nhd_sub, #california
  nv_nhd = nv_nhd_sub, #nevada
  az_nhd = az_nhd_sub, #arizona
  nm_nhd = nm_nhd_sub, #new mexico
  co_nhd = co_nhd_sub, #colorado
  #southern great plains
  tx_nhd = tx_nhd_sub, #texas
  ks_nhd = ks_nhd_sub, #kansas
  ok_nhd = ok_nhd_sub, #oklahoma
  #Northwest
  wa_nhd = wa_nhd_sub, #washington
  or_nhd = or_nhd_sub, #oregon
  id_nhd = id_nhd_sub #idaho
)


#==========================================================
# load all regional nhd datasets
load("data/raw/nhd_regions/northeast_nhd.RData")
load("data/raw/nhd_regions/midwest_nhd.RData")
load("data/raw/nhd_regions/ngp_nhd.RData")
load("data/raw/nhd_regions/sgp_nhd.RData")
load("data/raw/nhd_regions/southeast_nhd.RData")
load("data/raw/nhd_regions/southwest_nhd.RData")
load("data/raw/nhd_regions/northwest_nhd.RData")


# combine into full list

full_nhd = list(
  ne_nhd = ne_nhd,
  mw_nhd = mw_nhd,
  npg_nhd = ngp_nhd, 
  sgp_nhd = sgp_nhd, 
  se_nhd = se_nhd, 
  sw_nhd = sw_nhd, 
  nw_nhd = nw_nhd
)


#save(full_nhd, file="data/raw/all_states_nhd.RData")

