###### load data from Figures_SWFireClim.R
# ADAPTED from Figures_SWFireClim.R
#
# SW Climate-wildfire manuscript figures
# draws from code and data in MTBS_SWClimate.R
# MAC 3/5/24
# WIN11 RStudio Version 11/12/24
# Shiny App utils version 1/21/26
#####

##### analyze fires and mtbs fireperim climate -------
library(tidyverse)
library(ggplot2)
library(cowplot)
library(sp)

##### load data
## function
rowSd <- function (x, na.rm=FALSE) apply(X=x, MARGIN=1, FUN=sd, na.rm=na.rm)
##

# data from process_mtbs_climate.R
load("C:/Users/Crimmins/OneDrive - University of Arizona/RProjects/SWFireClimate_manuscript/data/mtbsSW_ecoreg.RData")
load("C:/Users/Crimmins/OneDrive - University of Arizona/RProjects/SWFireClimate_manuscript/data/AZNM_mtbs_fires_climate_3moRoll.RData")

# filter out border state fires based on event ID
perimsCrop$event_st<-substr(perimsCrop$Event_ID,1,2)
perimsCrop<-subset(perimsCrop, event_st %in% c("AZ","NM"))

# drop fires without groupVeg
#sum(perimsCrop$BurnBndAc[perimsCrop$GROUPVEG=="Fill-Not Mapped"])/sum(perimsCrop$BurnBndAc)
perimsCrop<-subset(perimsCrop, !(GROUPVEG %in% c("Fill-Not Mapped")))

# add in fire seasons
perimsCrop$month<-as.numeric(format(perimsCrop$Ig_Date,"%m"))
perimsCrop$seas<-cut(perimsCrop$month,c(0,3,6,9,12))
levels(perimsCrop$seas) = c("JFM","AMJ","JAS","OND")

# add in fire size class
perimsCrop$fireSizeClass<-cut(perimsCrop$BurnBndAc, c(0,4999,9999,49999,99999,499999,Inf))
levels(perimsCrop$fireSizeClass)<-c("F","G","H","I","J","K")
#table(mtbsDF$fireSizeClass)
perimsCrop$fireSizeClass2<-cut(perimsCrop$BurnBndAc, c(0,4999,Inf))
levels(perimsCrop$fireSizeClass2)<-c("F","G+")
table(perimsCrop$fireSizeClass2)

# limit to 2021 and earlier fires
perimsCrop<-subset(perimsCrop, year<=2021)

# create DF
mtbsDF<-sf::st_drop_geometry(perimsCrop)
# droplevels
mtbsDF<-droplevels(mtbsDF)
#mtbsDF$month<-as.numeric(format(mtbsDF$Ig_Date,"%m"))
#mtbsDF$seas<-cut(mtbsDF$month,c(0,3,6,9,12))
#levels(mtbsDF$seas) = c("JFM","AMJ","JAS","OND")
######

##### convert acres to hectares
mtbsDF$BurnBndAc<-round(mtbsDF$BurnBndAc/2.471,0)
#####


##### load AZ/NM climate data from _process_AZNM_Climate.R
# load("./data/AZNM_climate_3moRoll_12moZ.RData")
# anoms<-ecoClim[[1]]
# anoms$year<-as.numeric(format(anoms$dates,"%Y"))
#####

##### load processed fireClim data from MTBS_SWClimate.R
# reload fireClim data frame
#fireClim <- readRDS("./data/fireClim.Rds")
fireClim <- readRDS("C:/Users/Crimmins/OneDrive - University of Arizona/RProjects/SWFireClimate_manuscript/data/fireClim_corrected011826.Rds")
#fireClim <- subset(fireClim, fireSize>=10000)
#####

# save key vars to RData file
save(perimsCrop, mtbsDF, fireClim, file="./data/SWFireClimate_data.RData")

