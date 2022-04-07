#Create table of explosion data for MB seal bomb & harbor porpoise paper

#Anne Simonis  #7/27/2021
library(sjPlot)
library(lubridate)
library(dplyr)
library(suncalc)

setwd('F:/Analysis/Explosion Parameters/2022-01-27')
EXFiles<-dir(pattern="Explosions.rda")

EXDF<-data.frame()
for(f in 1:length(EXFiles)){
  load(EXFiles[f])
  DetDF$Site<-substr(EXFiles[f],1,2)
  EXDF<-rbind(EXDF,DetDF)
}

EXDF$hms<-with_tz(EXDF$hms,tz="America/Los_Angeles")
EXDF$Hour<-hour(EXDF$hms)
EXDF$Date<-as.Date(EXDF$hms)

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
EXDF$Diel<-NA 
for(d in 1:nrow(SunTimes)){
  #10min labels
  DayInd<-which(EXDF$hms>SunTimes$sunrise[d] & EXDF$hms<SunTimes$sunset[d])
  NightInd<-which(EXDF$hms>SunTimes$sunset[d] & EXDF$hms<SunTimes$sunrise[d+1])
  
  EXDF$Diel[DayInd]<-'Day'
  EXDF$Diel[NightInd]<-'Night'
  
}
# EXDF$Diel<-as.factor(EXDF$Diel)


####################
Hourly<-EXDF %>%
  group_by(Site,Date,Hour)%>%
  summarise(HourCount=n(), cumSELhour = 10*log10(sum(10^(SELtime/10))))

SELcumHour<-Hourly %>%
  group_by(Site) %>%
  summarize(SELcumHour = paste0(round(median(cumSELhour)),' ','(',round(max(cumSELhour)),')'))

Hourly<-Hourly %>%
  group_by(Site) %>%
  summarise(MPH = max(HourCount))

Daily<-EXDF %>%
  group_by(Site,Date) %>%
  summarise(DayCount = n(),
            cumSELday = 10*log10(sum(10^(SELtime/10))))

SELcumDay<-Daily %>%
  group_by(Site) %>%
  summarize(SELcumDay = paste0(round(median(cumSELday)),' ','(',round(max(cumSELday)),')'))

Daily<-Daily %>%
  summarise(TotalEX = sum(DayCount),
            EPD = length(which(DayCount>0)),
            MaxPerDay=max(DayCount))

Overall<-EXDF %>%
  group_by(Site) %>%
  summarise(
    PCT_Night=round(100*length(which(Diel=="Night"))/n()),
    PeakdB = paste(round(median(PeakdB)),' ','(',round(max(PeakdB)),')',sep=""),
    SEL    = paste(round(median(SELtime)),' ','(',round(max(SELtime)),')',sep=""),
    SELhf  = paste(round(median(SELwHF)),' ','(', round(max(SELwHF)),')',sep=""),
    Peak = paste(round(median(PeakFreq)),' ','(', round(max(PeakFreq)),')',sep=""),
    Dur =  paste(1000*round(median(Dur90),3),' ','(', 1000*round(max(Dur90),3),')',sep=""))


FinalTable<-merge(Daily,Hourly,by="Site")
FinalTable<-merge(FinalTable,Overall,by="Site")
FinalTable<-merge(FinalTable,SELcumHour,by="Site")
FinalTable<-merge(FinalTable,SELcumDay,by="Site")

FinalTable <-FinalTable %>% 
  relocate(SELcumHour,.after=SELhf) %>%
  relocate(SELcumDay,.after=SELcumHour)

ColHeaders <-c('Site','N=','EPD','Daily Max','Hourly Max','% Night',
               'P0-pk','SEL','SELHF','SELcumHour','SELcumDay',
               'Peak Freq','Dur')

setwd('F:/Analysis/Explosion Parameters')
tab_df(FinalTable,alternate.rows=T,
       title="Descriptive statistics of explosion detections at each site, including 
       total explosions (N=), explosion positive days (EPD),
       maximum number of explosions per day (Daily Max) and per hour (Hourly Max), and
       percentage of explosions present during the night (% Night). 
       The median and maximum (in parentheses) zero-to-peak sound pressure level 
       (P0-pk, units=), sound exposure level (SEL, units=),
       HF-weighted sound exposure level (SELHF, units=),
       hourly and daily cumulative sound exposure level (cSELhour & cSELday, units=),
       peak frequency (Peak Freq, units=Hz), and duration (Dur, units=milliseconds). ",
       col.header=ColHeaders,
       file = "ExplosionTable_Apr07.doc")

#Plot with unweighted SEL threshold for TTS from Lucke et al 2009 
ggplot(EXDF,aes(Date,SELtime))+geom_point(aes(color=Site))+geom_hline(yintercept=164,color="red")

cumSELhour$DateTime<-as.POSIXct(paste(cumSELhour$Date,cumSELhour$Hour,format='%Y-%m-%d %H',tz="UTC"))

ggplot(cumSELhour,aes(DateTime,cumSELhour))+geom_point(aes(color=Site))+
  geom_hline(yintercept=164,color="red")
ggplot(cumSELday,aes(Date,cumSELday))+geom_point(aes(color=Site))+
  geom_hline(yintercept=164,color="red")

#Compare sites
SBDP<-filter(EXDF,Site %in% c('SB','DP'))
SBPPSC<-filter(EXDF,Site %in% c('SB','PP','SC'))
DPPPSC<-filter(EXDF,Site %in% c('DP','PP','SC'))
#Compare SEL
kruskal.test(SELdB~Site,SBDP)
kruskal.test(SELdB~Site,SBPPSC)
kruskal.test(SELdB~Site,DPPPSC)



