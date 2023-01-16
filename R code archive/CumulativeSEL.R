#Calculate Cumulative SEL over 1 hour and 24 hour periods
#24 hour periods = noon to noon
#Anne Simonis
#31 March 2022

library(dplyr)
library(lubridate)
library(ggplot2)

#Load model dataframe with porpoise presence
load('F:/Analysis/Full Dataframes/DP_SB_Dataframe.rda')

#Load Explosion Parameters with HF weighted SEL values
load('F:/Analysis/Explosion Parameters/2022-01-27/DP01_Explosions.rda')
DetDFdp<-DetDF
DetDFdp$Site<-'DP'

load('F:/Analysis/Explosion Parameters/2022-01-27/SB01_Explosions.rda')
DetDFsb<-DetDF
DetDFsb$Site<-"SB"
DetDF<-rbind(DetDFdp,DetDFsb)

#Group by Site
#Calculate cumulative SEL per hour
# SELcum<-10*log10(sum(10^(SELdB/10)))

CumHour<-DetDF %>% 
  select(Site,Date,Hour,SELtime,SELwHF)%>%
  filter(!is.na(SELtime))%>%
  group_by(Site,Date,Hour)%>%
  summarize(SELcumHour_HF = 10*log10(sum(10^(SELwHF/10))),
            SELcumHour=10*log10(sum(10^(SELtime/10))),
            EXSum = n()) 

#Exposure Period (24 hours) starting/ending at noon each day
#Create sequence of start/end times starting at noon PDT (Noon PDT = 19:00 UTC)
DF$Date<-as.Date(DF$interval)
StartDate<-as.POSIXct(paste(min(DF$Date),"19:00"),format="%Y-%m-%d %H:%M",tz="UTC")
EndDate<-as.POSIXct(paste(max(DF$Date),"19:00"),format="%Y-%m-%d %H:%M",tz="UTC")
ExposureDates<-seq(StartDate,EndDate, by="24 hours")

#Assign each value to a 24-hour Exposure Period
CumHour$DateTime<-as.POSIXct(paste(CumHour$Date,CumHour$Hour),format="%Y-%m-%d %H",tz="UTC")

CumHour$ExpP24<-NA

for(t in 2:length(ExposureDates)){
  Ind<-which(CumHour$DateTime>ExposureDates[t-1]& CumHour$DateTime<=ExposureDates[t])
  if(length(Ind)<1){next}
  CumHour$ExpP24[Ind]<-t
}

#Cumulative SEL over 24 hours
CumDay<-CumHour %>%
  group_by(Site,ExpP24)%>%
  summarize(SELcum24_HF = 10*log10(sum(10^(SELcumHour_HF/10))),
            SELcum24 = 10*log10(sum(10^(SELcumHour/10))),
            EXDaySum = sum(EXSum))

#Plot Histograms for each site
ggplot(CumHour,aes(SELcumHour,fill=Site))+geom_histogram()+facet_grid(Site~.)
ggplot(CumDay,aes(SELcum24,fill=Site))+geom_histogram()+facet_grid(Site~.)


#Calculate Hourly and Daily Porpoise presence, regardless if explosions were present or not
PorpHour<-DF %>% 
  select(Site,Date,Hour,PPpres)%>%
  group_by(Site,Date,Hour)%>%
  summarize(PPHour = sum(PPpres)/length(PPpres))%>%
  transform(PPHourPres = ifelse(PPHour>0,1,0))

#Assign each value to a 24-hour Exposure Period
PorpHour$DateTime<-as.POSIXct(paste(PorpHour$Date,PorpHour$Hour),format="%Y-%m-%d %H",tz="UTC")
PorpHour$ExpP24<-NA

for(t in 2:length(ExposureDates)){
  Ind<-which(PorpHour$DateTime>ExposureDates[t-1]& PorpHour$DateTime<=ExposureDates[t])
  if(length(Ind)<1){next}
  PorpHour$ExpP24[Ind]<-t
}

PorpDay<-PorpHour %>%
  group_by(Site,ExpP24)%>%
  summarize(PPDay = sum(PPHour)/length(PPHour))%>%
  transform(PPDayPres = ifelse(PPDay>0,1,0))

#Combine Explosion and Porpoise dataframes
#Add Time Lag to plot porpoise presence following explosions
DF <-DF%>%
  transform(PPlag1=dplyr::lag(PPpres,1))

HourDF<-left_join(PorpHour,CumHour,by=c("Site","ExpP24","Hour")) %>% 
  select(Site,Hour,PPHour,PPHourPres,DateTime.x,ExpP24,SELcumHour,SELcumHour_HF,EXSum)%>%
  transform(PPlag1=dplyr::lag(PPHourPres,1),PPlag2=dplyr::lag(PPHourPres,2),
            Site=as.factor(Site))

DayDF<-left_join(PorpDay,CumDay,by=c("Site","ExpP24")) %>% 
  select(Site,PPDay,PPDayPres,ExpP24,SELcum24,SELcum24_HF,EXDaySum)%>%
  transform(PPlag1=dplyr::lag(PPDay,1))


#Distance to TTS thresholds assuming spherical spreading (20logR)
TTS_SEL = 164
minSEL = min(DetDF$SELtime)
DeltaDB = TTS_SEL - minSEL
Range = 10^(DeltaDB/20)



#Plots
SELcumHour<-ggplot(CumHour,aes(SELcumHour,fill=Site))+geom_histogram()+
  facet_grid(Site~.)
SELcumDay<-ggplot(CumDay,aes(SELcum24,fill=Site))+geom_histogram()+
  facet_grid(Site~.)

SELwPPHour<-ggplot(HourDF,aes(SELcumHour_HF,PPlag1))+geom_smooth(method="gam")+
  facet_grid(Site~.)+geom_point()+scale_y_reverse()

SELwPPDay<-ggplot(DayDF,aes(SELcum24_HF,PPlag1))+geom_smooth(method="gam")+
  facet_grid(Site~.)+geom_point()+scale_y_reverse()



#Models
library(mgcv)
# F1<-formula(PPlag1~s(SELcumHour_HF,by=Site)+s(EXSum))
# F1.1<-formula(PPlag1~s(SELcumHour_HF,by=Site)+s(EXSum,by=Site))
# F2<-formula(PPlag1~s(EXSum))
# F2.1<-formula(PPlag1~s(EXSum,by=Site))
# F3<-formula(PPlag1~s(SELcumHour_HF))
# F3.1<-formula(PPlag1~s(SELcumHour_HF,by=Site))
# 
# M1<-gam(F1,family=binomial,data=HourDF)
# M1.1<-gam(F1.1,family=binomial,data=HourDF)
# M2<-gam(F2,family=binomial,data=HourDF)
# M2.1<-gam(F2.1,family=binomial,data=HourDF)
# M3<-gam(F3,family=binomial,data=HourDF)
# M3.1<-gam(F3.1,family=binomial,data=HourDF)
# 
# AIC(M1,M1.1,M2,M2.1,M3,M3.1)
# plot(M1,shade=T,scale=0,pages=1,all.terms=T,rug=TRUE)
# plot(M1.1,shade=T,scale=0,pages=1,all.terms=T,rug=TRUE)
# 
# plot(M2,shade=T,scale=0,pages=1,all.terms=T,rug=TRUE)
# plot(M2.1,shade=T,scale=0,pages=1,all.terms=T,rug=TRUE)
# plot(M3,shade=T,scale=0,pages=1,all.terms=T,rug=TRUE)
# plot(M3.1,shade=T,scale=0,pages=1,all.terms=T,rug=TRUE)

DPHour<-filter(HourDF,Site=="DP",!SELcumHour_HF=='NA')
SBHour<-filter(HourDF,Site=="SB",!SELcumHour_HF=='NA')

F1<-formula(PPlag1~s(SELcumHour_HF)+s(EXSum,k=3))
F1.1<-formula(PPlag1~s(SELcumHour_HF,k=2)+s(EXSum,k=3))
F2<-formula(PPlag1~s(SELcumHour_HF))
F3<-formula(PPlag1~s(EXSum,k=3))

#DP model
DP1<-gam(F1,data=DPHour,family=binomial)
DP1.1<-gam(F1.1,data=DPHour,family=binomial)
DP2<-gam(F2,data=DPHour,family=binomial)
DP3<-gam(F3,data=DPHour,family=binomial)

SB1<-(gam(F1,data=SBHour,family=binomial))
SB2<-(gam(F2,data=SBHour,family=binomial))
SB3<-(gam(F3,data=SBHour,family=binomial))

AIC(SB1,SB2,SB3)
AIC(DP1,DP1.1,DP2,DP3)


#Model Plots
#https://cran.r-project.org/web/packages/mgcViz/vignettes/mgcviz.html
library(mgcViz)
library(tidymv)

b<-getViz(SB1)
plot_smooths(SB1,SELcumHour_HF,transform=plogis)
plot_smooths(SB1,EXSum,transform=plogis)

pdf('cumSEL_SB.pdf',6,4)
print(plot(b,allTerms=T),pages=1)
dev.off()

c<-getViz(DP1.1)
pdf('cumSEL_DP.pdf',6,4)
print(plot(c,allTerms=T),pages=1)
dev.off() 

plot_smooths(DP1,SELcumHour_HF,transform=plogis)
plot_smooths(DP1,EXSum,transform=plogis)


#Predict
DPHour$pred<-predict(DP1.1,DPHour,type="response")

