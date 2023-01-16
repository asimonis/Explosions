#Porpoise / Explosion models at hourly scale

#Required packages
library(mgcv)
library(lunar)
library(lubridate)
library(tibbletime)
library(mgcViz)
library(dplyr)

DFDir<-'G:/Analysis/Full Dataframes'
setwd(DFDir)
load('DP_SB_Dataframe.rda')

DF$Date<-as.Date(DF$interval)
rollsum_24<-tibbletime::rollify(sum,window=24)
rollmed_24<-tibbletime::rollify(median,window=24)

PorpHour<-DF %>% 
  group_by(Site,Date,Hour)%>%
  summarize(PPHour = sum(PPpres)/length(PPpres),
            EXsum = sum(EXsum),
            BBbestMed = median(BB_16000.48000),
            LIllum = median(LIllum))%>%
  transform(PPHourPres = ifelse(PPHour>0,1,0),
            EXsumLastHour = dplyr::lead(EXsum,1),
            EXsumLastDay=rollsum_24(EXsum),
            BBbestMedLastHour = dplyr::lead(BBbestMed,1),
            BBbestMedLastDay = rollmed_24(BBbestMed))

PorpHourDP<-filter(PorpHour,Site=="DP")
PorpHourSB<-filter(PorpHour,Site=="SB")

#SB
#Just Explosions (Last Hour)
F1<-formula(PPHourPres~te(Hour, LIllum, bs = c("cc", "cc"))+s(EXsumLastHour,k=3))
#Just Explosions (Last Day)
F2<-formula(PPHourPres~te(Hour, LIllum, bs = c("cc", "cc"))+s(EXsumLastDay,k=3))
#Just Noise (Last Hour)
F3<-formula(PPHourPres~te(Hour, LIllum, bs = c("cc", "cc"))+s(BBbestMedLastHour))
#Just Noise (Last Day)
F4<-formula(PPHourPres~te(Hour, LIllum, bs = c("cc", "cc"))+s(BBbestMedLastDay))

SB1<-gam(F1,family=binomial,data=PorpHourSB)
SB2<-gam(F2,family=binomial,data=PorpHourSB)
SB3<-gam(F3,family=binomial,data=PorpHourSB)
SB4<-gam(F4,family=binomial,data=PorpHourSB)
AIC(SB1,SB2,SB3,SB4)

#Explosions (winner from above) and Noise (winner from above)
F5<-formula(PPHourPres~te(Hour, LIllum, bs = c("cc", "cc"))+s(EXsumLastDay,k=3)+s(BBbestMedLastHour))
SB5<-gam(F5,family=binomial,data=PorpHourSB)

AIC(SB1,SB2,SB3,SB4,SB5)

summary(SB5)
setwd('F:/Analysis/Plots/ModelPlots/2022April')
b<-getViz(SB5)
pdf('SB_Model.pdf',6,6)
print(plot(b,allTerms=T),pages=1)
dev.off()

check(b,
      a.qq = list(method = "tnorm", 
                  a.cipoly = list(fill = "light blue")), 
      a.respoi = list(size = 0.5), 
      a.hist = list(bins = 10))


sink(file='SB_model.txt')
print(summary(SB5))
sink()

# #second term
# o<-plot(sm(b,2))
# 
# o+l_fitLine(colour="red")+
#   l_rug(mapping=aes(x=x,y=y),alpha=0.8)+
#   l_ciLine(mul=5,colour="blue",linetype=2)+
#   l_points(shape=19,size=1,alpha=0.1)+theme_classic()

#DP
DP1<-gam(F1,family=binomial,data=PorpHourDP)
DP2<-gam(F2,family=binomial,data=PorpHourDP)
DP3<-gam(F3,family=binomial,data=PorpHourDP)
DP4<-gam(F4,family=binomial,data=PorpHourDP)
AIC(DP1,DP2,DP3,DP4)

#Explosions (winner from above) and Noise (winner from above)
F5dp<-formula(PPHourPres~te(Hour, LIllum, bs = c("cc", "cc"))+s(EXsumLastDay,k=3)+s(BBbestMedLastDay))
F5dpConstrained<-formula(PPHourPres~te(Hour, LIllum, bs = c("cc", "cc"))+s(EXsumLastDay,k=3)+s(BBbestMedLastDay,k=5))

DP5<-gam(F5dp,family=binomial,data=PorpHourDP)
DP5c<-gam(F5dpConstrained,family=binomial,data=PorpHourDP)
AIC(DP1,DP2,DP3,DP4,DP5,DP5c)

c<-getViz(DP5c)
pdf('DP_Model.pdf',6,6)
print(plot(c,allTerms=T),pages=1)
dev.off()

check(c,
      a.qq = list(method = "tnorm", 
                  a.cipoly = list(fill = "light blue")), 
      a.respoi = list(size = 0.5), 
      a.hist = list(bins = 10))

sink(file='DP_model.txt')
print(summary(DP5c))
sink()

concurvity(DP5, full=FALSE) 

library(gridExtra)
PorpHourSB$DateTime<-as.POSIXct(paste(PorpHourSB$Date,PorpHourSB$Hour,format="%Y-%m-%d %H",tz='UTC'))
SBBB<-ggplot(PorpHourSB,aes(DateTime,BBbestMed))+geom_point()+geom_smooth()+theme_bw()
SBPP<-ggplot(PorpHourSB,aes(DateTime,PPHour))+geom_smooth()+theme_bw()
SBEX<-ggplot(PorpHourSB,aes(DateTime,EXsumDay))+geom_point()+geom_smooth()+theme_bw()

setwd('E:/Analysis/Plots/Porpoise and Explosions')
pdf('EX_BB_PP_SB.pdf',6,8)
grid.arrange(SBEX,SBBB,SBPP,nrow=3)  
dev.off()


PorpHourDP$DateTime<-as.POSIXct(paste(PorpHourDP$Date,PorpHourDP$Hour,format="%Y-%m-%d %H",tz='UTC'))
DPBB<-ggplot(PorpHourDP,aes(DateTime,BBbestMed))+geom_point()+geom_smooth()+theme_bw()
DPPP<-ggplot(PorpHourDP,aes(DateTime,PPHour))+geom_smooth()+theme_bw()
DPEX<-ggplot(PorpHourDP,aes(DateTime,EXsumDay))+geom_point()+geom_smooth()+theme_bw()
pdf('EX_BB_PP_DP.pdf',6,8)
grid.arrange(DPEX,DPBB,DPPP,nrow=3)  
dev.off()

