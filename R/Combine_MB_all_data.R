#Prep data for statistical analyses
#Anne Simonis 12 Jan 2021

#Load packages
library(lubridate)
library(ggplot2)
library(dplyr)
library(grid)
library(gridExtra)
library(scales)
library(suncalc)
library(beepr)

#Define Site info & file locations
SSDirPP<-'D:/Analysis/Soundscape Metrics/DP02/16kHz-48kHz'
SSDirAll<-'D:/Analysis/Soundscape Metrics/DP02/20Hz - 48kHz'
Dep<-'DP02'
PpDir<-'D:/Analysis/Detection Dataframes'
EXDir<-'D:/Analysis/Explosion Parameters/2022-01-27'

fileBBMed<-paste(Dep,'_BB_10min.csv',sep="")
fileBB99<-paste(Dep,'_BB_pct99_10min.csv',sep="")
filePp<-paste(Dep,'_PPM.rda',sep="")
fileEx<-paste(Dep,'_Explosions.rda',sep="")

savedir<-'D:/Analysis/Full Dataframes'
file10<-paste(Dep,'_BB_10min.rda',sep="")

#Load porpoise data
setwd(PpDir)
load(filePp)

#Load explosion data
setwd(EXDir)
load(fileEx)
EX<-filter(DetDF,Decision=="True")

#Load Soundscape Metrics
#Broadband noise in full recording range (20Hz-48kHz)
setwd(SSDirAll)

BBMed<-read.csv(fileBBMed,header=TRUE)
BBMed$Date<-strptime(BBMed$yyyy.mm.ddTHH.MM.SSZ,format="%Y-%m-%dT%H:%M:%OSZ",tz="UTC")
BBMed$Date<-as.POSIXct(BBMed$Date)
BBMed$Hour<-hour(BBMed$Date)
BBMed<-filter(BBMed,Date>PPdf$MinuteBins[1]) #only keep noise data for times after recorder was in the water
BBMed$interval<-BBMed$Date
BBMed$Date<-as.Date(BBMed$Date)

BB99<-read.csv(fileBB99,header=TRUE)
BB99$Date<-strptime(BB99$yyyy.mm.ddTHH.MM.SSZ,format="%Y-%m-%dT%H:%M:%OSZ",tz="UTC")
BB99$Date<-as.POSIXct(BB99$Date)
BB99$Hour<-hour(BB99$Date)
BB99<-filter(BB99,Date>PPdf$MinuteBins[1]) #only keep noise data for times after recorder was in the water
BB99$interval<-BB99$Date
BB99$Date<-as.Date(BB99$Date)

BBMed10<-select(BBMed,interval,BB_20.48000)
BB9910<-select(BB99,interval,BB_20.48000)

#Broadband noise in range of best porpoise hearing (16kHz-48kHz)
setwd(SSDirPP)

BBMed<-read.csv(fileBBMed,header=TRUE)
BBMed$Date<-strptime(BBMed$yyyy.mm.ddTHH.MM.SSZ,format="%Y-%m-%dT%H:%M:%OSZ",tz="UTC")
BBMed$Date<-as.POSIXct(BBMed$Date)
BBMed$Hour<-hour(BBMed$Date)
BBMed<-filter(BBMed,Date>PPdf$MinuteBins[1]) #only keep noise data for times after recorder was in the water
BBMed$interval<-BBMed$Date
BBMed$Date<-as.Date(BBMed$Date)

BB99<-read.csv(fileBB99,header=TRUE)
BB99$Date<-strptime(BB99$yyyy.mm.ddTHH.MM.SSZ,format="%Y-%m-%dT%H:%M:%OSZ",tz="UTC")
BB99$Date<-as.POSIXct(BB99$Date)
BB99$Hour<-hour(BB99$Date)
BB99<-filter(BB99,Date>PPdf$MinuteBins[1]) #only keep noise data for times after recorder was in the water
BB99$interval<-BB99$Date
BB99$Date<-as.Date(BB99$Date)

BBMed10_PP<-select(BBMed,interval,BB_16000.48000)
BB9910_PP<-select(BB99,interval,BB_16000.48000)

#Break into 10-min, hourly & daily timescales
#10 MIN(Soundscape metrics are already at 10 min timescale)
PP10<-PPdf %>%
  mutate(interval=floor_date(MinuteBins,unit="hour")+lubridate::minutes(floor(minute(MinuteBins)/10)*10)) %>%
  group_by(interval) %>%
  mutate(PPM=sum(PPPres)) %>%
  select(interval,PPM)

PP10<-unique(PP10)
PP10$PPpres<-1*(PP10$PPM>0)
PP10$PPpres<-1*(PP10$PPM>0)

if(Dep=='DP02'){EX10<-data.frame(interval = min(PP10$interval), EXsum=0,SELcum=NA,ImpMax=NA)}else{
  EX10<-EX %>%
    mutate(interval=floor_date(hms,unit="hour")+minutes(floor(minute(hms)/10)*10)) %>%
    group_by(interval) %>%
    mutate(EXsum=length(FS),SELcum=10*log10(sum(10^(SELtime/10))),ImpMax=max(ImpdB)) %>%
    select(interval,EXsum,SELcum,ImpMax)
}

EX10<-unique(EX10)


#Combine porpoise, explosion, TOL, BB data into one dataframe
DF10<-Reduce(function(x,y) merge(x,y,all=TRUE),list(PP10,EX10,BBMed10,BBMed10_PP))

#Create variable for Explosion Presence
DF10$EXpres<-1*(DF10$EXsum>0)


#Fill in gaps where no explosions were detected
DF10$EXpres[is.na(DF10$EXpres)]<-0
DF10$EXsum[is.na(DF10$EXsum)]<-0

#Retrieve sunrise and sunset SunTimes
lat = 36.986333
lon = -122.199194
startdate = as.POSIXct("2019-8-1", tz="America/Los_Angeles")
enddate = as.POSIXct("2020-03-1", tz="America/Los_Angeles")

date<-as.Date(seq(from=startdate,to=enddate,by="day"))
SunTimes<-getSunlightTimes(date = date, lat = lat, lon = lon,keep = c( "sunrise", "sunset"), tz = "America/Los_Angeles")
SunTimes$sunriseH<-hour(SunTimes$sunrise)
SunTimes$sunsetH<-hour(SunTimes$sunset)

#Assign Diel category to each time period
DF10$Diel<-NA 
DF10$interval<-with_tz(DF10$interval,tz="America/Los_Angeles")
for(d in 1:nrow(SunTimes)){
  #10min labels
  DayInd10<-which(DF10$interval>SunTimes$sunrise[d] & DF10$interval<SunTimes$sunset[d])
  NightInd10<-which(DF10$interval>SunTimes$sunset[d] & DF10$interval<SunTimes$sunrise[d+1])

  DF10$Diel[DayInd10]<-'Day'
  DF10$Diel[NightInd10]<-'Night'

}
DF10$Diel<-as.factor(DF10$Diel)

##Time since last explosion
EXTimes<-which(DF10$EXpres==1)
DF10$MinSinceEX<-NA
DF10$MinSinceEX[EXTimes]<-0

for(f in EXTimes[1]:nrow(DF10)){
  if(!is.na(DF10$MinSinceEX[f])){
    LastExplosion<-DF10$interval[f]
    next}else{
      DF10$MinSinceEX[f]<-as.numeric(difftime(DF10$interval[f],LastExplosion,units="min"))
    }
}

#Assign Site
DF10$Site<-substr(Dep,1,2)

#Save data for each site
setwd(savedir)
save(DF10,file=file10)

beepr::beep(sound=2)
