# 1. Load Porpoise and seal bomb data
#Required packages
library(mgcv)
library(lunar)
library(lubridate)
library(ggplot2)
library(dplyr)
library(tibbletime)
library(gridExtra)
library(beepr)
library(viridis)
library(here)

DFDir<-here('data')
savedir<-here('plots','permutation')

files<-dir(path=DFDir,pattern='10min')
fullfiles<-dir(path=DFDir,pattern='10min',full.names = TRUE)

for(f in 1:length(files)){
Dep<-substr(files[f],1,2)

load(fullfiles[f])
#rename data frame for easier processing
if(Dep=='DP'){DF<-DP}
if(Dep=='SB'){DF<-SB}
  
#Introduce time lag for explosions in previous 10 min, 1 hour, 24 hours (144 bins)
rollsum_6<-tibbletime::rollify(sum,window=6)
rollsum_36<-tibbletime::rollify(sum,window=36) #6 hours
rollsum_72<-tibbletime::rollify(sum,window=72) #12 hours
rollsum_108<-tibbletime::rollify(sum,window=108) #18 hours
rollsum_144<-tibbletime::rollify(sum,window=144) #24 Hours
rollsum_180<-tibbletime::rollify(sum,window=180) #30 Hours
rollsum_216<-tibbletime::rollify(sum,window=216) #36 Hours
rollsum_252<-tibbletime::rollify(sum,window=252) #42 Hours
rollsum_288<-tibbletime::rollify(sum,window=288) #48 Hours

rollmed_60<-tibbletime::rollify(median,window=6)
rollmed_144<-tibbletime::rollify(median,window=144)

rollmean_60<-tibbletime::rollify(mean,window=6)

DF<-transform(DF,EXsumPrev10 = dplyr::lag(EXsum,1),
              EXsumPrevHour=rollsum_6(EXsum),
              EXsumPrev6Hours=rollsum_36(EXsum),
              EXsumPrev12Hours=rollsum_72(EXsum),
              EXsumPrev18Hours=rollsum_108(EXsum),
              EXsumPrevDay=rollsum_144(EXsum),
              EXsumPrev30Hours = rollsum_180(EXsum),
              EXsumPrev36Hours = rollsum_216(EXsum),
              EXsumPrev42Hours = rollsum_252(EXsum),
              BBMedPrev10=dplyr::lag(BB_16000.48000,1),
              BBMedPrevHour=round(rollmed_60(BB_16000.48000)),BBMedPrevDay=round(rollmed_144(BB_16000.48000)),
              EXsumPrev2Day=rollsum_288(EXsum),PPMeanHour=rollmean_60(PPpres)) 

#Were explosions present in previous 10 min, hour, day?  ##Could do this with 'ifelse' function above
DF$ExPres10<-1*(DF$EXsumPrev10>0) 
DF$ExPresHour<-1*(DF$EXsumPrevHour>0)
DF$ExPres6Hours<-1*(DF$EXsumPrev6Hours>0)
DF$ExPres12Hours<-1*(DF$EXsumPrev12Hours>0)
DF$ExPres18Hours<-1*(DF$EXsumPrev18Hours>0)
DF$ExPresDay<-1*(DF$EXsumPrevDay>0)
DF$ExPres30Hours<-1*(DF$EXsumPrev30Hours>0)
DF$ExPres36Hours<-1*(DF$EXsumPrev36Hours>0)
DF$ExPres42Hours<-1*(DF$EXsumPrev42Hours>0)
DF$ExPres2Day<-1*(DF$EXsumPrev2Day>0)

#Keep daytime or nighttime values
DF<-filter(DF,Diel=="Night")

# 2. Find mean PPM when seal bombs are present (hourly, daily)
ObservedMeanM<-mean(DF$PPpres[which(DF$ExPres10==1)],na.rm=1)
ObservedMeanH<-mean(DF$PPpres[which(DF$ExPresHour==1)],na.rm=1)  
ObservedMean6H<-mean(DF$PPpres[which(DF$ExPres6Hours==1)],na.rm=1)  
ObservedMean12H<-mean(DF$PPpres[which(DF$ExPres12Hours==1)],na.rm=1)  
ObservedMean18H<-mean(DF$PPpres[which(DF$ExPres18Hours==1)],na.rm=1)
ObservedMeanD<-mean(DF$PPpres[which(DF$ExPresDay==1)],na.rm=1)
ObservedMean30H<-mean(DF$PPpres[which(DF$ExPres30Hours==1)],na.rm=1)
ObservedMean36H<-mean(DF$PPpres[which(DF$ExPres36Hours==1)],na.rm=1)
ObservedMean42H<-mean(DF$PPpres[which(DF$ExPres42Hours==1)],na.rm=1)
ObservedMean2D<-mean(DF$PPpres[which(DF$ExPres2Day==1)],na.rm=1)

#3. Randomly draw PPpres to create a distribution
n<-10000
ExpectedMeanM<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$ExPres10,na.rm=TRUE),replace=FALSE)
  ExpectedMeanM[p]<-mean(DF$PPpres[random])
}

ExpectedMeanH<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$ExPresHour,na.rm=TRUE),replace=FALSE)
  ExpectedMeanH[p]<-mean(DF$PPpres[random])
}

ExpectedMean6H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$ExPres6Hours,na.rm=TRUE),replace=FALSE)
  ExpectedMean6H[p]<-mean(DF$PPpres[random])
}

ExpectedMean12H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$ExPres12Hours,na.rm=TRUE),replace=FALSE)
  ExpectedMean12H[p]<-mean(DF$PPpres[random])
}

ExpectedMean18H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$ExPres18Hours,na.rm=TRUE),replace=FALSE)
  ExpectedMean18H[p]<-mean(DF$PPpres[random])
}

ExpectedMeanD<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$ExPresDay,na.rm=TRUE),replace=FALSE)
  ExpectedMeanD[p]<-mean(DF$PPpres[random])
}

ExpectedMean30H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$ExPres30Hours,na.rm=TRUE),replace=FALSE)
  ExpectedMean30H[p]<-mean(DF$PPpres[random])
}

ExpectedMean36H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$ExPres36Hours,na.rm=TRUE),replace=FALSE)
  ExpectedMean36H[p]<-mean(DF$PPpres[random])
}

ExpectedMean42H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$ExPres42Hours,na.rm=TRUE),replace=FALSE)
  ExpectedMean42H[p]<-mean(DF$PPpres[random])
}

ExpectedMean2D<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$ExPres2Day,na.rm=TRUE),replace=FALSE)
  ExpectedMean2D[p]<-mean(DF$PPpres[random])
}

# Probability of observation
pMin<-length(which(ExpectedMeanM<=ObservedMeanM))/length(ExpectedMeanM)
pHour<-length(which(ExpectedMeanH<=ObservedMeanH))/length(ExpectedMeanH)
p6Hour<-length(which(ExpectedMean6H<=ObservedMean6H))/length(ExpectedMean6H)
p12Hour<-length(which(ExpectedMean12H<=ObservedMean12H))/length(ExpectedMean12H)
p18Hour<-length(which(ExpectedMean18H<=ObservedMean18H))/length(ExpectedMean18H)
pDay<-length(which(ExpectedMeanD<=ObservedMeanD))/length(ExpectedMeanD)
p30Hour<-length(which(ExpectedMean30H<=ObservedMean30H))/length(ExpectedMean30H)
p36Hour<-length(which(ExpectedMean36H<=ObservedMean36H))/length(ExpectedMean36H)
p42Hour<-length(which(ExpectedMean42H<=ObservedMean42H))/length(ExpectedMean42H)
p2Day<-length(which(ExpectedMean2D<=ObservedMean2D))/length(ExpectedMean2D)

Time<-c(0,1,6,12,18,24,30,36,42,48)
Prob<-c(pMin,pHour,p6Hour,p12Hour,p18Hour,pDay,p30Hour,p36Hour,p42Hour,p2Day)
Expected<-c(mean(ExpectedMeanM),mean(ExpectedMeanH),mean(ExpectedMean6H),
            mean(ExpectedMean12H),mean(ExpectedMean18H),mean(ExpectedMeanD),mean(ExpectedMean30H),
            mean(ExpectedMean36H),mean(ExpectedMean42H),mean(ExpectedMean2D))

Observed<-c(ObservedMeanM,ObservedMeanH,ObservedMean6H,
            ObservedMean12H,ObservedMean18H,ObservedMeanD,ObservedMean30H,
            ObservedMean36H,ObservedMean42H,ObservedMean2D)

sig<-ifelse(Prob<0.05,'p<0.05','p>0.05')
SimulationDF<-data.frame(Time,Expected,Observed,Prob,sig)


DF10Min<-data.frame(ExpectedMean=ExpectedMeanM,Time=0)
DF1H<-data.frame(ExpectedMean=ExpectedMeanH,Time=1)
DF6H<-data.frame(ExpectedMean=ExpectedMean6H,Time=6)
DF12H<-data.frame(ExpectedMean=ExpectedMean12H,Time=12)
DF18H<-data.frame(ExpectedMean=ExpectedMean18H,Time=18)
DF24H<-data.frame(ExpectedMean=ExpectedMeanD,Time=24)
DF30H<-data.frame(ExpectedMean=ExpectedMean30H,Time=30)
DF36H<-data.frame(ExpectedMean=ExpectedMean36H,Time=36)
DF42H<-data.frame(ExpectedMean=ExpectedMean42H,Time=42)
DF48H<-data.frame(ExpectedMean=ExpectedMean2D,Time=48)

DF<-rbind(DF10Min,DF1H,DF6H,DF12H,DF18H,DF24H,DF30H,DF36H,DF42H,DF48H)

if(Dep=='DP'){fillcolor='#482878FF'}else{fillcolor="#20A387FF"}

ggplot()+ geom_violin(data=DF,aes(as.factor(Time),ExpectedMean))+
  geom_point(data=SimulationDF,aes(as.factor(Time),Observed,col='Observed',shape=sig,group=1),size=3)+
  geom_line(data=SimulationDF,aes(as.factor(Time),Observed,col='Observed'),group=1)+
  geom_point(data=SimulationDF,aes(as.factor(Time),Expected,col='Expected',group=1),size=1)+
  geom_line(data=SimulationDF,aes(as.factor(Time),Expected,col='Expected'),group=1)+
  ggtitle(paste0('Site ',substr(Dep,1,2),': Night ','\n Mean porpoise presence in 10 min bin following explosions'))+
  xlab('Time (hours)')+ylab('Mean Porpoise Presence')+
  scale_shape_manual("",breaks=c('p<0.05','p>0.05'),values=c(8,20))+
  scale_color_manual("",breaks=c("Observed","Expected"),values=c(fillcolor,'gray'))+
  labs()+theme_bw()

setwd(savedir)
plotname=paste0(substr(Dep,1,2),'Night_Randomization_Summary.png')
ggsave(plotname,device = 'png',height = 4,width=6,units="in")

}
