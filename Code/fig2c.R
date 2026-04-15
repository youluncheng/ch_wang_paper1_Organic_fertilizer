
library(terra)
library(data.table)
library(metafor)

# read the raster with climatic data 
r.clim <- terra::rast('D:/BaiduNetdiskDownload/climate.tif')

# read the raster with soil data
r.soil <- terra::rast('D:/BaiduNetdiskDownload/soil.tif')

# read the raster with cropping data
r.crop <- rast('D:/BaiduNetdiskDownload/ma_crops.tif')

# read the earlier prepared file with tillage practices
r.till <- terra::rast('D:/BaiduNetdiskDownload/tillage.tif')

# read the earlier prepared file with manure N dose
r.nman <- terra::rast('D:/BaiduNetdiskDownload/nofert.tif')

# read the earlier prepared file with fertilizer N dose
r.nfert <- terra::rast('D:/BaiduNetdiskDownload/nifert.tif')

# read the earlier prepared file with cropping intensity
r.cropint <- terra::rast('D:/BaiduNetdiskDownload/cropintensity.tif')

# read the earlier prepared file with Organic and inorganic fertilizers
r.ndmloss <- terra::rast('D:/BaiduNetdiskDownload/ndmloss.tif')

# # read the earlier prepared file with MAIZE
# r.maize <- terra::rast('D:/BaiduNetdiskDownload/maize.tif')
# 
# # read the earlier prepared file with WHEAT
# r.wheat <- terra::rast('D:/BaiduNetdiskDownload/wheat.tif')
# 
# # read the earlier prepared file with RICE
# r.rice <- terra::rast('D:/BaiduNetdiskDownload/rice.tif')
#########################################################################
# add all rasters

# clear environment
rm(list= ls())

# what rasters are in data
rfiles <- list.files('D:/BaiduNetdiskDownload/基础情景', pattern = 'tif$',full.names = TRUE)
rfiles <- rfiles[!grepl('cropland',rfiles)]

# read in raster files
r.ma <- terra::sds(rfiles)

# convert to raster
r.ma <- terra::rast(r.ma)

# convert rasters to data.table

# set first to xy data.frame (NA=FALSE otherwise gridcels are removed) 
r.df <- as.data.frame(r.ma,xy = TRUE, na.rm = FALSE)

# convert to data.table
r.dt <- as.data.table(r.df)

# setnames
setnames(r.dt,old = c('climate_mat', 'climate_pre','soil_isric_phw_mean_0_5','soil_isric_clay_mean_0_5','soil_isric_soc_mean_0_5',
                      'nifert_nfert_nh4','nifert_nfert_no3','nofert_nofert','cropintensity_cropintensity'),
         new = c('mat','pre','phw','clay','soc','nh4','no3','nam','cropintensity'),skip_absent = T)

# select only land area
r.dt <- r.dt[!(is.na(mat)|is.na(pre))]
r.dt <- r.dt[!(is.na(tillage_RICE) & is.na(tillage_MAIZ) & is.na(tillage_other) & is.na(tillage_wheat))]
r.dt <- r.dt[!(is.na(ma_crops_RICE) & is.na(ma_crops_MAIZ)& is.na(ma_crops_other) & is.na(ma_crops_wheat))]

# replace area with 0 when missing
cols <- colnames(r.dt)[grepl('^ma_|nh4|no3|nam',colnames(r.dt))]
r.dt[,c(cols) := lapply(.SD,function(x) fifelse(is.na(x),0,x)),.SDcols = cols]
cols <- colnames(r.dt)[grepl('^tillage',colnames(r.dt))]
r.dt[,c(cols) := lapply(.SD,function(x) fifelse(is.na(x),1,x)),.SDcols = cols]
r.dt[is.na(cropintensity), cropintensity := 1]
r.dt[is.na(ndmloss_ndm_loss_cat), ndmloss_ndm_loss_cat := 0]

# melt the data.table
r.dt.melt <- melt(r.dt,
                  id.vars = c('x','y','mat', 'pre','phw','clay','nh4','no3','nam','soc','cropintensity','ndmloss_ndm_loss_cat'),
                  measure=patterns(area="^ma_crops", tillage ="^tillage_"),
                  variable.factor = FALSE,
                  variable.name = 'croptype')

# set the crop names (be aware, its the order in ma_crops)
r.dt.melt[,cropname := c('rice','maize','other','wheat')[as.numeric(croptype)]]

# set names to tillage practices 
r.dt.melt[, till_name := 'conventional']
r.dt.melt[tillage %in% c(3,4,7), till_name := 'no-till']
# derive the meta-analytical model

# read data  
d1 <- readxl::read_xlsx('D:/BaiduNetdiskDownload/organic_fertilizer_conghui.xlsx',sheet = 3)
d1 <- as.data.table(d1)


# add CV for NUE treatment and estimate the SD for missing ones 
d2<-d1
CV_yieldt_bar<-mean(d2$yieldt_sd[is.na(d2$yieldt_sd)==FALSE]/d2$yieldt_mean[is.na(d2$yieldt_sd)==FALSE])
d2$yieldt_sd[is.na(d2$yieldt_sd)==TRUE]<-d2$yieldt_mean[is.na(d2$yieldt_sd)==TRUE]*1.25*CV_yieldt_bar

CV_yieldc_bar<-mean(d2$yieldc_sd[is.na(d2$yieldc_sd)==FALSE]/d2$yieldc_mean[is.na(d2$yieldc_sd)==FALSE])
d2$yieldc_sd[is.na(d2$yieldc_sd)==TRUE]<-d2$yieldc_mean[is.na(d2$yieldc_sd)==TRUE]*1.25*CV_yieldc_bar

# clean up column names
setnames(d2,gsub('\\/','_',gsub(' |\\(|\\)','',colnames(d2))))
setnames(d2,tolower(colnames(d2)))

# calculate effect size (NUE)
es21 <- escalc(measure = "ROM", data = d2,
               m1i = yieldt_mean, sd1i = yieldt_sd, n1i = replication,
               m2i = yieldc_mean, sd2i = yieldc_sd, n2i = replication )

# convert to data.tables
d02 <- as.data.table(es21)

# what are the treatments to be assessed
d02.treat <- data.table(treatment =  c('ALL',unique(d02$management)))

# what are labels
d02.treat[treatment=='ALL',desc := 'All']
d02.treat[treatment=='OF',desc := 'OF']
d02.treat[treatment=='green manure',desc := 'green_manure']
d02.treat[treatment=='CFN_60_100',desc := 'CFN_60_100']
d02.treat[treatment=='CFN_30_60',desc := 'CFN_30_60']
d02.treat[treatment=='CFN_0_30',desc := 'CFN_0_30']
d02.treat[treatment=='CF',desc := 'CF']

# update the missing values for n_dose
d02[is.na(n_dose), n_dose := median(d2$n_dose,na.rm=TRUE)]
d02[is.na(mat), mat := median(d2$mat,na.rm=TRUE)]
d02[is.na(map), map := median(d2$map,na.rm=TRUE)]
d02[is.na(soc), soc := median(d2$soc,na.rm=TRUE)]
d02[is.na(ph), ph := median(d2$ph,na.rm=TRUE)]
d02[is.na(clay), clay := median(d2$clay,na.rm=TRUE)]

# scale the variables to unit variance
d02[,clay_scaled := scale(clay)]
d02[,soc_scaled := scale(soc)]
d02[,ph_scaled := scale(ph)]
d02[,mat_scaled := scale(mat)]
d02[,map_scaled := scale(map)]
d02[,n_dose_scaled := scale(n_dose)]

d02[,OF := fifelse(management == 'OF','yes','no')]
d02[,green_manure := fifelse(management == 'green manure','yes','no')]
d02[,`CFN_60_100` := fifelse(management == 'CFN_60_100','yes','no')]
d02[,`CFN_30_60` := fifelse(management=='CFN_30_60','yes','no')]
d02[,`CFN_0_30` := fifelse(management=='CFN_0_30','yes','no')]
d02[,CF := fifelse(management=='CF','yes','no')]

# make metafor model

m1 <- rma.mv(yi,vi,
             mods = ~CF + `CFN_60_100` + `CFN_0_30` + `CFN_30_60` + OF+green_manure + n_dose_scaled + crop_type + clay_scaled + soc_scaled + 
               ph_scaled + mat_scaled + map_scaled+ CF:map_scaled + CF:crop_type +  OF:mat_scaled -1,
             data = d02,
             random = list(~ 1|id), method="REML",sparse = TRUE)

# see model structure that need to be filled in to predict NUE as function of the system properties 
p1 <- predict(m1,addx=T)

# this is the order of input variables needed for model predictions (=newmods in predict function) 
m1.cols <- colnames(p1$X)

# make prediction dataset for situation that soil is fertilized by both organic and inorganic fertilizers, conventional fertilizer strategy 
dt.new <- copy(r.dt.melt)

# add the columns required for the ma model, baseline scenario 
dt.new[, CFno := fifelse(ndmloss_ndm_loss_cat == 1,1,0)]
dt.new[, CFyes := fifelse(ndmloss_ndm_loss_cat == 1,1,0)]
dt.new[, CFN_60_100yes := fifelse(ndmloss_ndm_loss_cat == 1,1,0)]
dt.new[, CFN_0_30yes := fifelse(ndmloss_ndm_loss_cat == 1,1,0)]
dt.new[, CFN_30_60yes := fifelse(ndmloss_ndm_loss_cat == 1,1,0)]
dt.new[, OFyes := fifelse(ndmloss_ndm_loss_cat == 1,1,0)]

dt.new[, n_dose_scaled := scale(nh4+no3+nam)]
# dt.new[, crop_typemaize := fifelse(cropname == "maize", 1, 0)]
dt.new[, crop_typerice := fifelse(cropname == "rice", 1, 0)]
dt.new[, crop_typewheat := fifelse(cropname == "wheat", 1, 0)]

dt.new[, clay_scaled := (clay * 0.1 - mean(d02$clay)) / sd(d02$clay)]
dt.new[, soc_scaled := (soc * 0.1 - mean(d02$soc)) / sd(d02$soc)]
dt.new[, ph_scaled := (phw * 0.1 - mean(d02$ph)) / sd(d02$ph)]
dt.new[, mat_scaled := (mat  - mean(d02$mat)) / sd(d02$mat)]
dt.new[, map_scaled := (pre - mean(d02$map)) / sd(d02$map)]

dt.new[, `CFyes:crop_typerice` := CFyes * crop_typerice]
dt.new[, `CFyes:crop_typewheat` := CFyes * crop_typewheat]
dt.new[, `CFyes:map_scaled` := CFyes * map_scaled]
dt.new[, `CFN_30_60yes:clay_scaled` := CFN_30_60yes * clay_scaled]
dt.new[, `OFyes:mat_scaled` := OFyes * mat_scaled]

dt.newmod <- as.matrix(dt.new[, mget(m1.cols)])

dt.pred <- as.data.table(predict(m1, newmods = dt.newmod, addx = FALSE))

setnames(dt.pred, 
         c("pred", "se", "ci.lb", "ci.ub", "pi.lb", "pi.ub"),
         c("pROMmean", "pROMse", "pROMcil", "pROMciu", "pROMpil", "pROMpiu"))

dt.new <- cbind(dt.new, dt.pred)

dt.new[, pROMmeanAbs := (exp(pROMmean) - 1) * 100]
dt.new[,pROMseAbs := (exp(pROMse) - 1) * 100]

############################################## scenario SI1 (CF) ################################################################

# make local copy 
dt.s1 <- copy(dt.new)

# baseline mean and sd for total N input
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]

dt.s1[, CFyes := fifelse(ndmloss_ndm_loss_cat == 1,0,1)]

# convert to matrix, needed for rma models 
dt.newmod <- as.matrix(dt.s1[,mget(c(m1.cols))])

# predict the NUE via MD model 
dt.pred.s1 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
cols <- c('pROMmean','pROMse','pROMcil','pROMciu','pROMpil','pROMpiu')
dt.s1[,c(cols) := dt.pred.s1]
dt.s1[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]


# select relevant columns of the baseline
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs,cropname,area)]

# select relevant columns of scenario 1 and merge
dt.fin <- merge(dt.fin,dt.s1[,.(x,y,s1 = pROMmeanAbs,cropname)],by=c('x','y','cropname'))

# estimate relative improvement via senario 1 
dt.fin[, improvement := s1 - base]

# estimate area weighted mean relative improvement 
dt.fin <- dt.fin[,list(improvement = weighted.mean(improvement,w = area)),by = c('x','y')]

# convert to spatial raster 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'D:/BaiduNetdiskDownload/scenario_S1(3).tif', overwrite = TRUE)

############################################## scenario SI1 (green_manure) ################################################################
# make local copy 
dt.s2 <- copy(dt.new)

# baseline mean and sd for total N input
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]

# update actions taken for scenario 1 
dt.s2[, CFN_60_100yes := fifelse(ndmloss_ndm_loss_cat == 1,0,1)]

# convert to matrix, needed for rma models 
dt.newmod <- as.matrix(dt.s2[,mget(c(m1.cols))])

# predict the NUE via MD model 
dt.pred.s2 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
cols <- c('pROMmean','pROMse','pROMcil','pROMciu','pROMpil','pROMpiu')
dt.s2[,c(cols) := dt.pred.s2]
dt.s2[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# select relevant columns of the baseline
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs,cropname,area)]

# select relevant columns of scenario 1 and merge
dt.fin <- merge(dt.fin,dt.s2[,.(x,y,s2 = pROMmeanAbs,cropname)],by=c('x','y','cropname'))

# estimate relative improvement via senario 1 
dt.fin[, improvement := s2 - base]

# estimate area weighted mean relative improvement 
dt.fin <- dt.fin[,list(improvement = weighted.mean(improvement,w = area)),by = c('x','y')]

# convert to spatial raster 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'D:/BaiduNetdiskDownload/scenario_S2(3).tif', overwrite = TRUE)



############################################## scenario SI2 (F_manure_D) ################################################################
# scenario SI2. the  combination of measures with change in OF (OF vs. MF)
# make local copy 
dt.s3 <- copy(dt.new)

# baseline mean and sd for total N input
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]

# update actions taken for scenario 1 
dt.s3[, CFN_0_30yes := fifelse(ndmloss_ndm_loss_cat == 1,0,1)]    

# convert to matrix, needed for rma models
dt.newmod <- as.matrix(dt.s3[,mget(c(m1.cols))])
# predict the NUE via MD model
dt.pred.s3 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
cols <- c('pROMmean','pROMse','pROMcil','pROMciu','pROMpil','pROMpiu')
dt.s3[,c(cols) := dt.pred.s3]
dt.s3[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# select relevant columns of the baseline
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs,cropname,area)]

# select relevant columns of scenario 1 and merge
dt.fin <- merge(dt.fin,dt.s3[,.(x,y,s3 = pROMmeanAbs,cropname)],by=c('x','y','cropname'))

# estimate relative improvement via senario 1 
dt.fin[, improvement := s3 - base]

# estimate area weighted mean relative improvement 
dt.fin <- dt.fin[,list(improvement = weighted.mean(improvement,w = area)),by = c('x','y')]

# convert to spatial raster 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'D:/BaiduNetdiskDownload/scenario_S3(3).tif', overwrite = TRUE)




############################################## scenario SI3 (F_manure) ################################################################
# scenario SI3. the combination of measures with change in RFP. (Optimized fertilizer strategy vs.Conventional fertilizer strategies)

# make local copy 
dt.s4 <- copy(dt.new)

# baseline mean and sd for total N input
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]

# update actions taken for scenario 1 
dt.s4[, CFN_30_60yes := fifelse(ndmloss_ndm_loss_cat == 1,0,1)]       

# convert to matrix, needed for rma models
dt.newmod <- as.matrix(dt.s4[,mget(c(m1.cols))])
# predict the NUE via MD model
dt.pred.s4 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
cols <- c('pROMmean','pROMse','pROMcil','pROMciu','pROMpil','pROMpiu')
dt.s4[,c(cols) := dt.pred.s4]
dt.s4[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# select relevant columns of the baseline
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs,cropname,area)]

# select relevant columns of scenario 1 and merge
dt.fin <- merge(dt.fin,dt.s4[,.(x,y,s4 = pROMmeanAbs,cropname)],by=c('x','y','cropname'))

# estimate relative improvement via senario 1 
dt.fin[, improvement := s4 - base]

# estimate area weighted mean relative improvement 
dt.fin <- dt.fin[,list(improvement = weighted.mean(improvement,w = area)),by = c('x','y')]

# convert to spatial raster 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'D:/BaiduNetdiskDownload/scenario_S4(3).tif', overwrite = TRUE)




############################################## scenario SI4 (OF) ################################################################
# scenario SI4. the combination of measures with change in RFR. (Optimized fertilizer strategy vs.Conventional fertilizer strategies)

# make local copy 
dt.s5 <- copy(dt.new)

# baseline mean and sd for total N input
dt.fert.bs <- dt.new[,list(mean = mean(nh4+no3+nam), sd = sd(nh4+no3+nam))]

# update actions taken for scenario 1 
dt.s5[, OFyes := fifelse(ndmloss_ndm_loss_cat == 1,0,1)]       

# convert to matrix, needed for rma models
dt.newmod <- as.matrix(dt.s5[,mget(c(m1.cols))])
# predict the NUE via MD model
dt.pred.s5 <- as.data.table(predict(m1,newmods = dt.newmod,addx=F))
cols <- c('pROMmean','pROMse','pROMcil','pROMciu','pROMpil','pROMpiu')
dt.s5[,c(cols) := dt.pred.s5]
dt.s5[,pROMmeanAbs := (exp(pROMmean) - 1) * 100]

# select relevant columns of the baseline
dt.fin <- dt.new[,.(x,y,base = pROMmeanAbs,cropname,area)]

# select relevant columns of scenario 1 and merge
dt.fin <- merge(dt.fin,dt.s5[,.(x,y,s5 = pROMmeanAbs,cropname)],by=c('x','y','cropname'))

# estimate relative improvement via senario 1 
dt.fin[, improvement := s5 - base]

# estimate area weighted mean relative improvement 
dt.fin <- dt.fin[,list(improvement = weighted.mean(improvement,w = area)),by = c('x','y')]

# convert to spatial raster 
r.fin <- terra::rast(dt.fin,type='xyz')
terra::crs(r.fin) <- 'epsg:4326'

# write as output
terra::writeRaster(r.fin,'D:/BaiduNetdiskDownload/scenario_S5(3).tif', overwrite = TRUE)







######################################### scenario_SI0 (CF) ##########################################################
library(ggplot2)
library(terra)
library(rnaturalearth)
library(sf)

theme_set(theme_bw(base_size = 12, base_family = "Arial"))

r2 <- terra::rast('D:/BaiduNetdiskDownload/scenario_S1(3).tif')
r2.p <- as.data.frame(r2, xy = TRUE)

valid_median <- median(r2.p$improvement[r2.p$improvement >= 0 & r2.p$improvement <= 30], na.rm = TRUE)

r2.p$improvement <- ifelse(r2.p$improvement < 0 | r2.p$improvement > 30, 
                           valid_median, 
                           r2.p$improvement)

world <- ne_countries(scale = "medium", returnclass = "sf")

breaks <- c(-1.8, -1.565, -1.51,-1.455, -1.3745, 0, 
            3.5, 3.6, 3.7, 3.95, 
            13, 14, 15, 15.6, 
            23, 23.5, 24, 24.5, 25, 26, 27, 29)
colors <- c(
  "#0A254D","#0d2e6b", "#2d60a8", "#3a7f9e", "#CEE8F4", "#EFF2F6",
  "#f0eebf", "#e7d77e", "#dfc94a", "#d5b72a",
  "#EDC174", "#e0b15d", "#d58e47", "#c76a31",
  "#c4515c", "#b23f56", "#9b3450", "#8c294a", "#7d1e44", "#6e1340", "#5f093a", "#50022f"
)

values <- scales::rescale(breaks, to = c(0,1))

final_plot <- ggplot() +
  geom_sf(data = world, color = "black", fill = "gray92", size = 0.2) +
  geom_tile(data = r2.p,
            aes(x = x, y = y, fill = improvement),
            alpha = 0.8) +
  scale_fill_gradientn(
    colors = colors,
    values = values,
    limits = c(-1.8, 30),
    na.value = "transparent",
    name = "Yield Change (%)"
  ) +
  labs(
    x = NULL, y = NULL,
    title = "CF"
  ) +
  annotate("text", x = -170, y = -45,
           label = paste("Mean:", 
                         round(mean(r2.p$improvement, na.rm = TRUE), 2), 
                         "%"),
           size = 13, color = "black", hjust = 0,
           family = "Arial") +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(
      family = "Arial",
      face = "bold",
      size = 38,
      hjust = 1,
      vjust = 0,
      margin = margin(b = 10)
    ),
    axis.title = element_blank(),
    axis.text  = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(t = 0, r = 5, b = 0, l = 5)
  ) +
  coord_sf(crs = 4326, default_crs = 4326, expand = FALSE)

print(final_plot)

ggsave(
  filename = "D:/BaiduNetdiskDownload/CF.png",
  plot = final_plot,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "transparent"
)



######################################### scenario_SI0 (60-100) ##########################################################
library(ggplot2)
library(terra)
library(rnaturalearth)
library(sf)

theme_set(theme_bw(base_size = 12, base_family = "Arial"))

r2 <- terra::rast('D:/BaiduNetdiskDownload/scenario_S2(3).tif')
r2.p <- as.data.frame(r2, xy = TRUE)

valid_median <- median(r2.p$improvement[r2.p$improvement >= 0 & r2.p$improvement <= 20], na.rm = TRUE)

r2.p$improvement <- ifelse(r2.p$improvement < 0 | r2.p$improvement > 20,
                           valid_median,
                           r2.p$improvement)

r2.p.mean <- paste0(round(mean(r2.p$improvement, na.rm = TRUE), 2), "%")

world <- ne_countries(scale = "medium", returnclass = "sf")

breaks <- c(-1.8, -1.565, -1.51,-1.455, -1.3745, 0, 
            3.5, 3.6, 3.7, 3.95, 
            13, 14, 15, 15.6, 
            23, 23.5, 24, 24.5, 25, 26, 27, 29)
colors <- c(
  "#0A254D","#0d2e6b", "#2d60a8", "#3a7f9e", "#CEE8F4", "#EFF2F6",
  "#f0eebf", "#e7d77e", "#dfc94a", "#d5b72a",
  "#EDC174", "#e0b15d", "#d58e47", "#c76a31",
  "#c4515c", "#b23f56", "#9b3450", "#8c294a", "#7d1e44", "#6e1340", "#5f093a", "#50022f"
)

values <- scales::rescale(breaks, to = c(0,1))

final_plot <- ggplot() +
  geom_sf(data = world, color = "black", fill = "gray92", size = 0.2) +
  geom_tile(data = r2.p,
            aes(x = x, y = y, fill = improvement),
            alpha = 0.8) +
  scale_fill_gradientn(
    colors = colors,
    values = values,
    limits = c(-1.8, 30),
    na.value = "transparent",
    name = "Yield Change (%)"
  ) +
  labs(
    x = NULL, y = NULL,
    title = "CFN 60-100"
  ) +
  annotate("text", x = -170, y = -45,
           label = paste("Mean:", 
                         round(mean(r2.p$improvement, na.rm = TRUE), 2), 
                         "%"),
           size = 13, color = "black", hjust = 0,
           family = "Arial") +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(
      family = "Arial",
      face = "bold",
      size = 38,
      hjust = 1,
      vjust = 0,
      margin = margin(b = 10)
    ),
    axis.title = element_blank(),
    axis.text  = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(t = 0, r = 5, b = 0, l = 5)
  ) +
  coord_sf(crs = 4326, default_crs = 4326, expand = FALSE)

print(final_plot)

ggsave(
  filename = "D:/BaiduNetdiskDownload/CFN 60-100.png",
  plot = final_plot,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "transparent"
)



######################################### scenario_SI0 (CFN_0_30) ##########################################################
library(ggplot2)
library(terra)
library(rnaturalearth)
library(sf)

theme_set(theme_bw(base_size = 12, base_family = "Arial"))

r2 <- terra::rast('D:/BaiduNetdiskDownload/scenario_S3(3).tif')
r2.p <- as.data.frame(r2, xy = TRUE)

valid_median <- median(r2.p$improvement[r2.p$improvement >= 0 & r2.p$improvement <= 20], na.rm = TRUE)

r2.p$improvement <- ifelse(r2.p$improvement < 0 | r2.p$improvement > 20,
                           valid_median,
                           r2.p$improvement)

r2.p.mean <- paste0(round(mean(r2.p$improvement, na.rm = TRUE), 2), "%")

world <- ne_countries(scale = "medium", returnclass = "sf")

breaks <- c(-1.8, -1.565, -1.51,-1.455, -1.3745, 0, 
            3.5, 3.6, 3.7, 3.95, 
            13, 14, 15, 15.6, 
            23, 23.5, 24, 24.5, 25, 26, 27, 29)
colors <- c(
  "#0A254D","#0d2e6b", "#2d60a8", "#3a7f9e", "#CEE8F4", "#EFF2F6",
  "#f0eebf", "#e7d77e", "#dfc94a", "#d5b72a",
  "#EDC174", "#e0b15d", "#d58e47", "#c76a31",
  "#c4515c", "#b23f56", "#9b3450", "#8c294a", "#7d1e44", "#6e1340", "#5f093a", "#50022f"
)

values <- scales::rescale(breaks, to = c(0,1))

final_plot <- ggplot() +
  geom_sf(data = world, color = "black", fill = "gray92", size = 0.2) +
  geom_tile(data = r2.p,
            aes(x = x, y = y, fill = improvement),
            alpha = 0.8) +
  scale_fill_gradientn(
    colors = colors,
    values = values,
    limits = c(-1.8, 30),
    na.value = "transparent",
    name = "Yield Change (%)"
  ) +
  labs(
    x = NULL, y = NULL,
    title = "CFN 0-30"
  ) +
  annotate("text", x = -170, y = -45,
           label = paste("Mean:", 
                         round(mean(r2.p$improvement, na.rm = TRUE), 2), 
                         "%"),
           size = 13, color = "black", hjust = 0,
           family = "Arial") +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(
      family = "Arial",
      face = "bold",
      size = 38,
      hjust = 1,
      vjust = 0,
      margin = margin(b = 10)
    ),
    axis.title = element_blank(),
    axis.text  = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(t = 0, r = 5, b = 0, l = 5)
  ) +
  coord_sf(crs = 4326, default_crs = 4326, expand = FALSE)

print(final_plot)

ggsave(
  filename = "D:/BaiduNetdiskDownload/CFN 0-30.png",
  plot = final_plot,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "transparent"
)



######################################### scenario_SI0 (CFN_30_60) ##########################################################
library(ggplot2)
library(terra)
library(rnaturalearth)
library(sf)

theme_set(theme_bw(base_size = 12, base_family = "Arial"))

r2 <- terra::rast('D:/BaiduNetdiskDownload/scenario_S4(3).tif')
r2.p <- as.data.frame(r2, xy = TRUE)

valid_median <- median(r2.p$improvement[r2.p$improvement >= 0 & r2.p$improvement <= 20], na.rm = TRUE)

r2.p$improvement <- ifelse(r2.p$improvement < 0 | r2.p$improvement > 20,
                           valid_median,
                           r2.p$improvement)

r2.p.mean <- paste0(round(mean(r2.p$improvement, na.rm = TRUE), 2), "%")

world <- ne_countries(scale = "medium", returnclass = "sf")

breaks <- c(-1.8, -1.565, -1.51,-1.455, -1.3745, 0, 
            3.5, 3.6, 3.7, 3.95, 
            13, 14, 15, 15.6, 
            23, 23.5, 24, 24.5, 25, 26, 27, 29)
colors <- c(
  "#0A254D","#0d2e6b", "#2d60a8", "#3a7f9e", "#CEE8F4", "#EFF2F6",
  "#f0eebf", "#e7d77e", "#dfc94a", "#d5b72a",
  "#EDC174", "#e0b15d", "#d58e47", "#c76a31",
  "#c4515c", "#b23f56", "#9b3450", "#8c294a", "#7d1e44", "#6e1340", "#5f093a", "#50022f"
)

values <- scales::rescale(breaks, to = c(0,1))

final_plot <- ggplot() +
  geom_sf(data = world, color = "black", fill = "gray92", size = 0.2) +
  geom_tile(data = r2.p,
            aes(x = x, y = y, fill = improvement),
            alpha = 0.8) +
  scale_fill_gradientn(
    colors = colors,
    values = values,
    limits = c(-1.8, 30),
    na.value = "transparent",
    name = "Yield Change (%)"
  ) +
  labs(
    x = NULL, y = NULL,
    title = "CFN 30-60"
  ) +
  annotate("text", x = -170, y = -45,
           label = paste("Mean:", 
                         round(mean(r2.p$improvement, na.rm = TRUE), 2), 
                         "%"),
           size = 13, color = "black", hjust = 0,
           family = "Arial") +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(
      family = "Arial",
      face = "bold",
      size = 38,
      hjust = 1,
      vjust = 0,
      margin = margin(b = 10)
    ),
    axis.title = element_blank(),
    axis.text  = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(t = 0, r = 5, b = 0, l = 5)
  ) +
  coord_sf(crs = 4326, default_crs = 4326, expand = FALSE)

print(final_plot)

ggsave(
  filename = "D:/BaiduNetdiskDownload/CFN 30-60.png",
  plot = final_plot,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "transparent"
)

######################################### scenario_SI0 (OF) ##########################################################
library(ggplot2)
library(terra)
library(rnaturalearth)
library(sf)

theme_set(theme_bw(base_size = 12, base_family = "Arial"))

r2 <- terra::rast('D:/BaiduNetdiskDownload/scenario_S5(3).tif')
r2.p <- as.data.frame(r2, xy = TRUE)

valid_median <- median(r2.p$improvement[r2.p$improvement >= -10 & r2.p$improvement <= 3], na.rm = TRUE)

r2.p$improvement <- ifelse(r2.p$improvement < -10 | r2.p$improvement > 3,
                           valid_median,
                           r2.p$improvement)

r2.p.mean <- paste0(round(mean(r2.p$improvement, na.rm = TRUE), 2), "%")

world <- ne_countries(scale = "medium", returnclass = "sf")

breaks <- c(-1.8, -1.565, -1.51,-1.455, -1.3745, 0, 
            3.5, 3.6, 3.7, 3.95, 
            13, 14, 15, 15.6, 
            23, 23.5, 24, 24.5, 25, 26, 27, 29)
colors <- c(
  "#0A254D","#0d2e6b", "#2d60a8", "#3a7f9e", "#CEE8F4", "#EFF2F6",
  "#f0eebf", "#e7d77e", "#dfc94a", "#d5b72a",
  "#EDC174", "#e0b15d", "#d58e47", "#c76a31",
  "#c4515c", "#b23f56", "#9b3450", "#8c294a", "#7d1e44", "#6e1340", "#5f093a", "#50022f"
)

values <- scales::rescale(breaks, to = c(0,1))

final_plot <- ggplot() +
  geom_sf(data = world, color = "black", fill = "gray92", size = 0.2) +
  geom_tile(data = r2.p,
            aes(x = x, y = y, fill = improvement),
            alpha = 0.8) +
  scale_fill_gradientn(
    colors = colors,
    values = values,
    limits = c(-1.8, 30),
    na.value = "transparent",
    name = "Yield Change (%)"
  ) +
  labs(
    x = NULL, y = NULL,
    title = "OF"
  ) +
  annotate("text", x = -170, y = -45,
           label = paste("Mean:", 
                         round(mean(r2.p$improvement, na.rm = TRUE), 2), 
                         "%"),
           size = 13, color = "black", hjust = 0,
           family = "Arial") +
  theme_void() +
  theme(
    legend.position = "none",
    plot.title = element_text(
      family = "Arial",
      face = "bold",
      size = 38,
      hjust = 1,
      vjust = 0,
      margin = margin(b = 10)
    ),
    axis.title = element_blank(),
    axis.text  = element_blank(),
    axis.ticks = element_blank(),
    plot.margin = margin(t = 0, r = 5, b = 0, l = 5)
  ) +
  coord_sf(crs = 4326, default_crs = 4326, expand = FALSE)

print(final_plot)

ggsave(
  filename = "D:/BaiduNetdiskDownload/OF.png",
  plot = final_plot,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "transparent"
)






library(ggplot2)
library(scales)
library(cowplot)

breaks <- c(-1.8, -1.565, -1.51,-1.455, -1.3745, 0, 
            3.5, 3.6, 3.7, 3.95, 
            13, 14, 15, 15.6, 
            23, 23.5, 24, 24.5, 25, 26, 27, 29)

colors <- c(
  "#0A254D","#0d2e6b", "#2d60a8", "#3a7f9e", "#CEE8F4", "#EFF2F6",
  "#f0eebf", "#e7d77e", "#dfc94a", "#d5b72a",
  "#EDC174", "#e0b15d", "#d58e47", "#c76a31",
  "#c4515c", "#b23f56", "#9b3450", "#8c294a", "#7d1e44", "#6e1340", "#5f093a", "#50022f"
)

values <- scales::rescale(breaks, to = c(0,1))

dummy <- data.frame(x=1, y=1, z=breaks)

legend_plot <- ggplot(dummy, aes(x=x, y=y, fill=z)) +
  geom_tile() +
  scale_fill_gradientn(
    colors = colors,
    values = values,
    limits = c(-1.8, 30),
    na.value = "transparent",
    guide = guide_colorbar(
      title = "Yield Change (%)",
      direction = "horizontal",
      barwidth = 40,
      barheight = 3,
      ticks = TRUE,
      ticks.linewidth = 1,
      label.position = "bottom",
      title.position = "top",
      title.hjust = 0.5,
      label.theme = element_text(
        family = "Arial",
        face = "bold",
        size = 30,
        color = "black"
      )
    )
  ) +
  theme_void() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(
      family = "Arial",
      face = "bold",
      size = 36
    )
  )

legend_only <- cowplot::get_legend(legend_plot)

ggsave(
  filename = "D:/BaiduNetdiskDownload/图例.png",
  plot = legend_only,
  width = 12,
  height = 3,
  dpi = 300,
  bg = "transparent"
)




library(magick)

read_and_pad <- function(path, pad = 20, width =3200, height = 1800) {
  img <- image_trim(image_read(path))
  img <- image_border(img, "transparent", paste0("0x", pad))
  img <- image_resize(img, paste0(width, "x", height, "!"))
  return(img)
}

img1 <- read_and_pad("D:/BaiduNetdiskDownload/OF.png")
img2 <- read_and_pad("D:/BaiduNetdiskDownload/CFN 60-100.png")
img3 <- read_and_pad("D:/BaiduNetdiskDownload/CFN 30-60.png")
img4 <- read_and_pad("D:/BaiduNetdiskDownload/CFN 0-30.png")
img5 <- read_and_pad("D:/BaiduNetdiskDownload/CF.png")

final_img <- image_append(c(img1, img2, img3, img4, img5), stack = TRUE)

image_write(final_img,
            path = "D:/BaiduNetdiskDownload/merged.png",
            density = 300)












library(magick)

main_img <- image_read("D:/BaiduNetdiskDownload/merged.png")
legend_img <- image_read("D:/BaiduNetdiskDownload/图例.png")

main_width <- image_info(main_img)$width

legend_img <- image_resize(legend_img, geometry_size_pixels(width = main_width, preserve_aspect = TRUE))

legend_img <- image_extent(
  legend_img,
  geometry = geometry_area(width = main_width, height = image_info(legend_img)$height),
  gravity = "NorthWest",
  color = "none"
)

main_img <- image_extent(
  main_img,
  geometry = geometry_area(width = main_width, height = image_info(main_img)$height + 50),
  gravity = "South",
  color = "none"
)

combined_img <- image_append(c(main_img, legend_img), stack = TRUE)

image_write(combined_img,
            path = "D:/BaiduNetdiskDownload/总.png",
            density = 300)