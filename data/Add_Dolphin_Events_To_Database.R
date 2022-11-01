library(RSQLite)
DBDir<-'F:/Analysis/Databases'
setwd(DBDir)
DriftDB<-'SB01_OdontoceteDetections_Events.sqlite3'

sqlite <- dbDriver("SQLite")
conn <- dbConnect(sqlite,DriftDB)
Events <- dbReadTable(conn, "Click_Detector_OfflineEvents")

Events$interval<-with_tz(Events$interal,tz="PST")
Events$EventEnd<-with_tz(Events$EventEnd,tz="PST")

SB$TtPres<-NA

for(i in 1:nrow(Events)){
  Ind<-which(SB$interval>=Events$UTC[i] & SB$interval<=Events$EventEnd[i])
  SB$TtPres[Ind]<-ifelse(length(Ind)>0,1,9) 
}
