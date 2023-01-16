library(RSQLite)
library(lubridate)

DBDir<-'E:/Analysis/Databases'
setwd(DBDir)
DriftDB<-'SB01_OdontoceteDetections_Events.sqlite3'

sqlite <- dbDriver("SQLite")
conn <- dbConnect(sqlite,DriftDB)
Events <- dbReadTable(conn, "Click_Detector_OfflineEvents")
Events$UTC<-as.POSIXct(Events$UTC,tz="UTC")

Events$EventStartPDT<-NA
Events$EventStartPDT<-with_tz(Events$UTC,tz="America/Los_Angeles")
Events$EventEndPDT<-with_tz(Events$EventEnd,tz="America/Los_Angeles")

SB$TtPres<-NA
SB$intervalEnd<-SB$interval + minutes(9)+seconds(59)

for(i in 1:nrow(SB)){
  Ind<-which(Events$EventStartPDT>SB$interval[i])
  SB$TtPres[Ind]<-ifelse(length(Ind)>0,1,0) 
}
