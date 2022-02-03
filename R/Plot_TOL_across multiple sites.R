#Load 99% TOL metrics at each site
#Subset for each site during times when explosions were unique to that site
#plot time series of TOL metrics at all available sites

DP<-read.csv('F:/Soundscape Analysis/DP/DP_TOL_pct99_10min.csv',header = TRUE)
DP$Site<-'DP'
fillin<-which(DP$yyyy.mm.ddTHH.MM.SSZ=="")
DP$yyyy.mm.ddTHH.MM.SSZ[fillin]<-DP$yyyy.mm.ddTHH.MM.SSZ.1[fillin]
DP$yyyy.mm.ddTHH.MM.SSZ.1<-NULL
remove(fillin)

SC<-read.csv('F:/Soundscape Analysis/SC01/metrics/SC01_TOL_pct99_10min.csv',header = TRUE)
SC$Site<-'SC'

SB<-read.csv('F:/Soundscape Analysis/SB/SB_TOL_pct99_10min.csv',header = TRUE)
SB$Site<-'SB'
fillin<-which(SB$yyyy.mm.ddTHH.MM.SSZ=="")
SB$yyyy.mm.ddTHH.MM.SSZ[fillin]<-SB$yyyy.mm.ddTHH.MM.SSZ.1[fillin]
SB$yyyy.mm.ddTHH.MM.SSZ.1<-NULL

PP<-read.csv('F:/Soundscape Analysis/PP01/metrics/PP01_TOL_pct99_10min.csv',header = TRUE)
PP$Site<-'PP'

MA<-read.csv('F:/Soundscape Analysis/MA01/metrics/MA01_TOL_pct99_10min.csv',header = TRUE)
MA$Site<-'MA'

TOL<-rbind(DP,SC,SB,PP,MA)
TOL$Date<-strptime(TOL$yyyy.mm.ddTHH.MM.SSZ,format="%Y-%m-%dT%H:%M:%OSZ",tz="UTC")
TOL$Date<-as.POSIXct(TOL$Date)

#Explosions at SC not detected at other sites
Nov21<-filter(TOL,Date>ymd_hms('2019-11-21 10:00:00') & Date<ymd_hms('2019-11-21 11:30:00'))
Nov21<-select(Nov21,Date,TOL_50,TOL_100,TOL_500,TOL_1000,TOL_10000,TOL_20000,Site)
Nov21<-melt(Nov21,id.vars=c("Date","Site"))

ggplot(Nov21,aes(Date,value,color=variable))+geom_point()+geom_line()+
  facet_grid(Site~.)+theme_bw()+ggtitle('SC: 1 Explosion at 10:56')+
  geom_vline(data=filter(Nov21,Site=='SC'),aes(xintercept = ymd_hms('2019-11-21 10:56:00'),color="red"))

Nov26<-filter(TOL,Date>ymd_hms('2019-11-26 20:00:00') & Date<ymd_hms('2019-11-26 21:10:00'))
Nov26<-select(Nov26,Date,TOL_50,TOL_100,TOL_500,TOL_1000,TOL_10000,TOL_20000,Site)
Nov26<-melt(Nov26,id.vars=c("Date","Site"))

ggplot(Nov26,aes(Date,value,color=variable))+geom_point()+geom_line()+
  facet_grid(Site~.)+theme_bw()+ggtitle('SC: 1 Explosion at 20:40')+
  geom_vline(data=filter(Nov26,Site=='SC'),aes(xintercept = ymd_hms('2019-11-26 20:40:00'),color="red"))

Dec09<-filter(TOL,Date>ymd_hms('2019-12-09 12:30:00') & Date<ymd_hms('2019-12-09 14:30:00'))
Dec09<-select(Dec09,Date,TOL_50,TOL_100,TOL_500,TOL_1000,TOL_10000,TOL_20000,Site)
Dec09<-melt(Dec09,id.vars=c("Date","Site"))

ggplot(Dec09,aes(Date,value,color=variable))+geom_point()+geom_line()+
  facet_grid(Site~.)+theme_bw()+ggtitle('SC: 1 Explosion at 13:35')+
  geom_vline(data=filter(Dec09,Site=='SC'),aes(xintercept = ymd_hms('2019-12-09 13:35:00'),color="red"))

#Explosions at DP not detected at other sites
Sep25<-filter(TOL,Date>ymd_hms('2019-09-25 19:00:00') & Date<ymd_hms('2019-09-25 21:00:00'))
Sep25<-select(Sep25,Date,TOL_50,TOL_100,TOL_500,TOL_1000,TOL_10000,TOL_20000,Site)
Sep25<-melt(Sep25,id.vars=c("Date","Site"))
Sep25$variable<-factor(Sep25$variable,levels=c('TOL_50','TOL_100','TOL_500','TOL_1000','TOL_10000','TOL_20000'))

ggplot(Sep25,aes(Date,value,color=variable))+geom_point()+geom_line()+
  facet_grid(Site~.)+theme_bw()+ggtitle('DP: 6 Explosions at 19:55-20:29')+
  geom_vline(data=filter(Sep25,Site=='DP'),aes(xintercept = ymd_hms('2019-09-25 19:55:06')))+
  geom_vline(data=filter(Sep25,Site=='DP'),aes(xintercept = ymd_hms('2019-09-25 20:01:06')))+
  geom_vline(data=filter(Sep25,Site=='DP'),aes(xintercept = ymd_hms('2019-09-25 20:10:56')))+
  geom_vline(data=filter(Sep25,Site=='DP'),aes(xintercept = ymd_hms('2019-09-25 20:13:21')))+
  geom_vline(data=filter(Sep25,Site=='DP'),aes(xintercept = ymd_hms('2019-09-25 20:19:07')))+
  geom_vline(data=filter(Sep25,Site=='DP'),aes(xintercept = ymd_hms('2019-09-25 20:29:39')))

#Explosions at SB not detected at other sites
Oct17<-filter(TOL,Date>ymd_hms('2019-10-17 19:30:00') & Date<ymd_hms('2019-10-17 21:00:00'))
Oct17<-select(Oct17,Date,TOL_50,TOL_100,TOL_500,TOL_1000,TOL_10000,TOL_20000,Site)
Oct17<-melt(Oct17,id.vars=c("Date","Site"))
Oct17$variable<-factor(Oct17$variable,levels=c('TOL_50','TOL_100','TOL_500','TOL_1000','TOL_10000','TOL_20000'))

ggplot(Oct17,aes(Date,value,color=variable))+geom_point()+geom_line()+
  facet_grid(Site~.)+theme_bw()+ggtitle('SB: 3 Explosions at 20:09-20:10')+
  geom_vline(data=filter(Oct17,Site=='SB'),aes(xintercept = ymd_hms('2019-10-17 20:09:24')))+
  geom_vline(data=filter(Oct17,Site=='SB'),aes(xintercept = ymd_hms('2019-10-17 20:09:31')))+
  geom_vline(data=filter(Oct17,Site=='SB'),aes(xintercept = ymd_hms('2019-10-17 20:10:03')))

             