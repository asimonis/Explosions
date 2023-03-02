
library(suncalc)
library(beepr)
library(dplyr)
library(lubridate)


DFDir<-'D:/Analysis/Full Dataframes'
savedir<-'D:/Analysis/Full Dataframes/After Sunset'

setwd(DFDir)

load('SB01_BB_10min.rda')

Dep<-'SB'
DF<-filter(DF10,Site==Dep)
DF$Month<-month(DF$interval)
DF$Date<-as.Date(DF$interval,tz="America/Los_Angeles")

#Label explosion characteristics as 0 during times without explosions
DF$SELcum<-ifelse(is.na(DF$SELcum),0,DF$SELcum)
DF$ImpMax<-ifelse(is.na(DF$ImpMax),0,DF$ImpMax)

#Define presence of porpoises over previous hour
rollsum_6<-tibbletime::rollify(sum,window=6)
DF$PPprevHour<-ifelse(rollsum_6(dplyr::lag(DF$PPpres,1))>0,1,0)

#Label nights and calculate cumulative sum of explosions over each night
startdate = as.POSIXct("2019-08-1", tz="America/Los_Angeles")
enddate = as.POSIXct("2020-09-30", tz="America/Los_Angeles")

DateSeq<-as.Date(seq(from=startdate,to=enddate,by="day"))
lat = 36.986333
lon = -122.199194
SunTimes<-getSunlightTimes(date = DateSeq, lat = lat, lon = lon,keep = c( "sunrise", "sunset"), tz = "America/Los_Angeles")

DF$NightCount<-NA
DF$EXcumsumNight<-NA
DF$MinAfterSunset<-NA

for(d in 1:nrow(SunTimes)){
  NightInd<-which(DF$interval>SunTimes$sunset[d] & DF$interval<SunTimes$sunrise[d+1])
  DF$NightCount[NightInd]<-d
  DF$EXcumsumNight[NightInd]<-cumsum(DF$EXsum[NightInd])
  DF$MinAfterSunset[NightInd] <- difftime(DF$interval[NightInd],SunTimes$sunset[d],units="min")
}


setwd(savedir)
SB01<-DF

save(SB01,file='SB01_10min_dataframe.rda')






