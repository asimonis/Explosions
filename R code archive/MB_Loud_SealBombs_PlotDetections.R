
library(plyr)
library(lubridate)
library(ggplot2)
library(gridExtra)
library(dplyr)
library(suncalc)


#Details for deployment of interest
#DP: 36.986333	-122.195194
#SB: 36.876389  -121.861417
#SC: 36.92385	-122.00496
#MA: 36.69643	-121.82996
#PP: 36.64803	-121.90788

lat = 36.986333
lon = -122.195194
startdate = as.POSIXct("2019-10-23", tz="UTC")
enddate = as.POSIXct("2020-02-26", tz="UTC")
DeploymentName = 'SB02'



#Start with 2 lists of file names for True and False detections
#Create function to convert file name into date w/hms

TrueDir<-'E:/Analysis/DetectorClips/SB02_ES_LoudExplosions/Detector Evaluation/True/'
FalseDir<-'E:/Analysis/DetectorClips/SB02_ES_LoudExplosions/Detector Evaluation/False/'
# TrueDir<-'D:/Monterey Bay Recordings/Analysis/Detector Clips/PP01_ES_LoudExplosions/Detector Evaluation/True/'
# FalseDir<-'D:/Monterey Bay Recordings/Analysis/Detector Clips/PP01_ES_LoudExplosions/Detector Evaluation/False/'


TrueFiles<-list.files(path=TrueDir,pattern=".wav")
FalseFiles<-list.files(path=FalseDir,pattern=".wav")

TrueDF<-lapply(TrueFiles,function(x){
  TrueExp<-gsub(DeploymentName,'',x)
  TrueDate=as_datetime(TrueExp,format='%Y%m%d_%H%M%S')
  TrueDF<-data.frame(date=TrueDate)
  TrueDF$hms<-as.POSIXct(TrueDF$date,format="%Y-%m-%d")
  TrueDF$date<-as.Date(TrueDF$hms)
  TrueDF$Hour<-hour(TrueDF$hms)
  TruesumDF<-ddply(TrueDF,.(hms,date,Hour),summarize,HourSum=length(Hour))
  TruesumDF$Detector<-'Energy Sum'
  TruesumDF$Decision<-'True'
  TruesumDF
})

TrueDF<-bind_rows(TrueDF)

##
FalseDF<-lapply(FalseFiles,function(x){
  FalseExp<-gsub(DeploymentName,'',x)
  FalseDate=as_datetime(FalseExp,format='%Y%m%d.%H%M%S')
  FalseDF<-data.frame(date=FalseDate)
  FalseDF$hms<-as.POSIXct(FalseDF$date,format="%Y-%m-%d")
  FalseDF$date<-as.Date(FalseDF$hms)
  FalseDF$Hour<-hour(FalseDF$hms)
  FalsesumDF<-ddply(FalseDF,.(hms,date,Hour),summarize,HourSum=length(Hour))
  FalsesumDF$Detector<-'Spec Corr High'
  FalsesumDF$Decision<-'False'
  FalsesumDF
})
FalseDF<-bind_rows(FalseDF)

##
#Bar Chart of Hourly Sums
ESDF<-rbind(FalseDF,TrueDF)

FDrate<-paste('False Detection Rate=',as.character(round(nrow(FalseDF)/nrow(ESDF),digits=2)))
TDrate<-paste('True Detection Rate=',as.character(round(nrow(TrueDF)/nrow(ESDF),digits=2)))

DetBar<-ggplot(ESDF,aes(x=Decision,fill=Decision,color=Decision))+geom_bar(stat="count")+
  coord_cartesian(clip='off')+
  annotate("text",x=1,y=nrow(FalseDF)/2,label=FDrate)+
  annotate("text",x=1,y=nrow(FalseDF)/3,label=paste('n= ',nrow(FalseDF)))+
  annotate("text",x=2,y=nrow(FalseDF)/2,label=TDrate)+
  annotate("text",x=2,y=nrow(FalseDF)/3,label=paste('n= ',nrow(TrueDF)))+
  theme_bw()+ggtitle(paste(DeploymentName,': Loud Explosion Detector Performance'))


#####
#Heatmap: number of explosions per hour per day
source('D:/Code/File2Date.r')

TrueES<- TrueDir
DetDF<-File2Date(TrueES,Detector="Energy Sum",Decision="True")

DetDFsum<-ddply(TrueDF,.(date,Hour),summarize,HourSum=length(Hour))

#Retrieve sunrise and sunset SunTimes
date<-as.Date(seq(from=startdate,to=enddate,by="day"))
SunTimes<-getSunlightTimes(date = date, lat = lat, lon = lon,keep = c( "sunrise", "sunset"), tz = "UTC")
SunTimes$sunriseH<-hour(SunTimes$sunrise)
SunTimes$sunsetH<-hour(SunTimes$sunset)

#Force Detection Dataframe to contain all dates of deployment
FullEffort<-left_join(SunTimes,TrueDF,by=c("date"))
TrueDF<-FullEffort
DetDFsum<-ddply(TrueDF,.(date,Hour),summarize,HourSum=length(Hour))
nada<-is.na(DetDFsum$Hour)
DetDFsum$HourSum[nada]<-0


plotAllLayers<-function(df){
  p<-ggplot(DetDFsum,aes(Hour,date))+geom_tile(aes(fill=HourSum),color="white")+
    scale_fill_gradient(low="blue",high="red", na.value = "grey50",limits=c(0,max(DetDFsum$HourSum)),
                        breaks=seq(from=0,to=max(DetDFsum$HourSum),by=max(DetDFsum$HourSum)/2),guide=guide_colourbar(title="Detections per Hour"))+theme_bw()+
    scale_y_date(breaks="1 week")+scale_x_continuous(limits=c(0,23))
  
  for(d in 1:nrow(SunTimes)-1){
    p<-p+geom_rect(data = SunTimes,inherit.aes=FALSE,aes(xmin = sunsetH, xmax = sunriseH, ymin = date, ymax = date+days(1)), fill = "grey",alpha=.01)

  }
  p<-p+geom_tile(aes(Hour,date,fill=HourSum),color="white")+ggtitle(paste(DeploymentName,': Loud Explosions',sep=""))
 
  return(p)
}

setwd('E:/Analysis/Plots')

plotname<-paste(DeploymentName,'_Loud Explosions','.jpg',sep="")
jpeg(plotname,width = 500, height = 500,quality=100)
plotAllLayers(df)
dev.off()

plotname<-paste(DeploymentName,'_DetectorPerformance','.jpg',sep="")
jpeg(plotname,width = 500, height = 300,quality=100)
DetBar
dev.off()


