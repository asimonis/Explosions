#Required packages
library(ggplot2)
library(dplyr)
library(suncalc)
library(lubridate)
library(here)
library(viridis)

setwd(here('data','Explosion Parameters'))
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
EXDF$Month<-month(EXDF$hms)
EXDF$Week<-factor(week(EXDF$hms),levels=c(seq(32,52,1),seq(1,9,1)))
EXDF$Site<-factor(EXDF$Site,levels=c('DP','SC','SB','MA','PP'))

# MonthSummary <-EXDF %>%
#   group_by(Site,Month) %>%
#   summarize(EXSum = n())
# 
# MonthSummary$Month<-factor(MonthSummary$Month,levels=c(8,9,10,11,12,1,2))
# ggplot(MonthSummary,aes(as.factor(Month),EXSum,fill=Site))+
#   geom_col(position = position_dodge2(width = 0.9, preserve = "single"))+
#   coord_flip()+theme_bw()
# 
# Weekly<-EXDF %>%
#   group_by(Site,Week,Month) %>%
#   summarise(WeekCount = n()) %>%
#   group_by(Site,Month,Week)%>%
#   summarise(TotalEX = sum(WeekCount),
#             EPW = length(which(WeekCount>0)),
#             MaxPerWeek=max(WeekCount))

Daily<-EXDF %>%
  group_by(Site,Date,Month,Week) %>%
  summarise(DayCount = n()) %>%
  group_by(Site,Month,Week)%>%
  summarise(TotalEX = sum(DayCount),
            EPD = length(which(DayCount>0)),
            MaxPerDay=max(DayCount))

EPDPlot<-ggplot(Daily,aes(as.factor(Week),EPD,fill=Site))+
  geom_col(position = position_dodge2(width = 0.2, preserve = "single"))+
  coord_flip()+theme_bw()+xlab('Month')+ylab('Explosion Positive Days')+
  theme(axis.title = element_text(size=10),
        # panel.grid.minor = element_line(colour = "gray90", size = 0.25),
        panel.grid.major = element_line(colour = "gray80", size = 0.25))+
  scale_fill_viridis(discrete = TRUE)+scale_x_discrete(drop=FALSE)

ggsave(filename=paste0('EPDPlot_',Sys.Date(),'.pdf'),EPDPlot,device='pdf',
       path=here('plots','porpoise_explosion'),
       width=2,height=5,units="in")



#How many explosion positive days across all sites?
EPDOverall<- length(unique(EXDF$Date))

Aug<-filter(EXDF,Month==8)
Sep<-filter(EXDF,Month==9)
AugSep<- nrow(Aug)+nrow(Sep)

AugSep<-filter(EXDF, Month %in% c(8,9))
SB_AugSep<-filter(AugSep,Site=="SB")
DP_AugSep<-filter(AugSep,Site=="DP")

length(unique(SB_AugSep$Date))
length(unique(DP_AugSep$Date))

NovDec<-filter(EXDF,Month %in% c(11,12))
nrow(filter(NovDec,Site=="SC"))
length(unique(NovDec$Date[which(NovDec$Site=="SC")]))

JanFeb<-filter(EXDF, Month %in% c(1,2))
PP_JanFeb<-filter(JanFeb,Site=="PP")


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

nrow(filter(EXDF,Diel=="Night"))/nrow(EXDF)

EXDF$wday<-wday(EXDF$Date)
nrow(filter(EXDF,wday %in% c(2,3,4,5,6)))/nrow(EXDF)
