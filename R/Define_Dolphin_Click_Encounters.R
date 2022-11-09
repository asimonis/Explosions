#Count whistles in 10 minute bins from SB01 Aug & September

#Anne Simonis 

#Required libraries
library(PAMpal)
library(PAMmisc)
library(RSQLite)
library(tidyverse)
library(beepr)
library(lubridate)

#Define time grouping
load('F:/Analysis/Full Dataframes/SB01_BB_10min.rda')
TimeDF<-data.frame(start=DF10$interval,
                   end=DF10$interval+minutes(10),
                   id= paste('SB01',seq(1,nrow(DF10),by=1),sep='_'))
TimeDF<-filter(TimeDF,month(start) %in% c(8,9))

#Create PAMPal Settings object
DBDir<-'F:/Analysis/Databases'
setwd(DBDir)
DriftDB<-'SB01_OdontoceteDetections.sqlite3'
bin = 'F:/Analysis/Binaries/SB01_Odontocete'
myPps <- PAMpalSettings(DriftDB,bin,sr_hz=96000,filterfrom_khz=2,
                        filterto_khz=NULL,winLen_sec=0.0025,
                        settings='XMLSettings.xml')

#Calculate parameters (create Acoustic Study)
SB01<-processPgDetections(myPps,mode='time',id='SB01',grouping =TimeDF)

#Save Results
savedir<-'F:/Analysis/Acoustic Studies'
setwd(savedir)
save(SB01,file='SB01_Odontocetes.rda')
beep()


#Keep events with certain conditions
#ici<0.4
#minimum 500 detections
SB01<-calculateICI(SB01,callType = 'click',type='data')
save(SB01,file='SB01_Odontocetes_wICI.rda')

for(e in seq_along(events(SB01))) {
  thisEv <- SB01[[e]]
  keepers<-filter(thisEv@ancillary$ici$All, ici<0.4)

  uids <- getClickData(thisEv)
  uids <- filter(uids,UID %in% keepers$UID)
  
  if(nrow(uids) < 500) {next}

  addPgEvent(db ='F:/Analysis/Databases/SB01_OdontoceteDetections_Events.sqlite3',
             binary = files(thisEv)$binaries,
             eventType = species(thisEv)$id,
             UIDs = unique(uids$UID),
             comment = paste0('Added by PAMpal, event ID: ', id(thisEv)))
}


#Create database with 'cleaned' events 
EventFileName<-paste('SB01','_Events.sqlite3',sep="")
NoiseFileName<-paste('SB01','_Noise.sqlite3',sep="") 

# #Create database with 'noise' events that were eliminated
# NoiseEvents<-setdiff(names(SB01@events),names(ADRIFTClean@events))
# for(e in seq_along(events(SB01))) {
#   if(names(SB01@events[e]) %in% NoiseEvents){
#     thisEv <- SB01[[e]]
#     uids <- bind_rows(lapply(getDetectorData(thisEv), function(x) {
#       x[c('UTC', 'UID')]
#     }))
#     if(nrow(uids) == 0) {
#       next
#     }
#     addPgEvent(db =NoiseFileName, #db = files(thisEv)$db,
#                binary = files(thisEv)$binaries,
#                eventType = species(thisEv)$id,
#                UIDs = unique(uids$UID),
#                comment = paste0('Added by PAMpal, event ID: ', id(thisEv)))
#   }}





