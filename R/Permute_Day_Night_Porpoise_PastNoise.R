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
DFdir<-'C:/Users/anne.simonis.NMFS/Documents/GitHub/Explosions/data'
savedir<-'D:/MB Backup/Analysis/Plots/Permutation'

Dep<-'DP'

#Load dataframe  
setwd(DFdir)
load('SB_10min_dataframe.rda')
load('DP_10min_dataframe.rda')

file<- paste0(Dep,'_Permutation_PastExplosions_',Sys.Date(),'.pdf')

# DF<-SB
DF<-DP
DF$Month<-month(DF$interval)
DF<-filter(DF,Month %in% c(8,9))

MaxH1<-tibbletime::rollify(max,window=6) 
MaxH2<-tibbletime::rollify(max,window=12) 
MaxH6<-tibbletime::rollify(max,window=36)
MaxH12<-tibbletime::rollify(max,window=72)
MaxH18<-tibbletime::rollify(max,window=108)
MaxH24<-tibbletime::rollify(max,window=144)
MaxH30<-tibbletime::rollify(max,window=180)
MaxH36<-tibbletime::rollify(max,window=216)
MaxH48<-tibbletime::rollify(max,window=288)

DF<-transform(DF,MaxNoisePrev10 = dplyr::lag(EXsum,1),
              MaxNoisePrevHour=MaxH1(BB_16000.48000),
              MaxNoisePrev6Hours=MaxH6(BB_16000.48000),
              MaxNoisePrev12Hours=MaxH12(BB_16000.48000),
              MaxNoisePrev18Hours=MaxH18(BB_16000.48000),
              MaxNoisePrev24Hours=MaxH24(BB_16000.48000),
              MaxNoisePrev30Hours = MaxH30(BB_16000.48000),
              MaxNoisePrev36Hours = MaxH36(BB_16000.48000),
              MaxNoisePrev48Hours = MaxH48(BB_16000.48000)) 

#Create High Noise Parameter (is noise > 90th percentile?)
HighNoise<-as.numeric(quantile(DF$BB_16000.48000,c(.9),na.rm=TRUE))
DF$HighNoise<-ifelse(DF$BBbestMed10>HighNoise,1,0)
DF$HighNoiseH1<-ifelse(DF$MaxNoisePrevHour>HighNoise,1,0)
DF$HighNoiseH6<-ifelse(DF$MaxNoisePrev6Hours>HighNoise,1,0)
DF$HighNoiseH12<-ifelse(DF$MaxNoisePrev12Hours>HighNoise,1,0)
DF$HighNoiseH18<-ifelse(DF$MaxNoisePrev18Hours>HighNoise,1,0)
DF$HighNoiseH24<-ifelse(DF$MaxNoisePrev24Hours>HighNoise,1,0)
DF$HighNoiseH30<-ifelse(DF$MaxNoisePrev30Hours>HighNoise,1,0)
DF$HighNoiseH36<-ifelse(DF$MaxNoisePrev36Hours>HighNoise,1,0)
DF$HighNoiseH48<-ifelse(DF$MaxNoisePrev48Hours>HighNoise,1,0)

#Keep daytime or nighttime values
DF<-filter(DF,Diel=="Night")

# 2. Find mean PPM when noise is high
ObservedMeanM<-mean(DF$PPpres[which(DF$HighNoise==1)],na.rm=1)
ObservedMeanH<-mean(DF$PPpres[which(DF$HighNoiseH1==1)],na.rm=1)
ObservedMean6H<-mean(DF$PPpres[which(DF$HighNoiseH6==1)],na.rm=1)
ObservedMean12H<-mean(DF$PPpres[which(DF$HighNoiseH12==1)],na.rm=1)
ObservedMean18H<-mean(DF$PPpres[which(DF$HighNoiseH18==1)],na.rm=1)
ObservedMean24H<-mean(DF$PPpres[which(DF$HighNoiseH24==1)],na.rm=1)
ObservedMean30H<-mean(DF$PPpres[which(DF$HighNoiseH30==1)],na.rm=1)
ObservedMean36H<-mean(DF$PPpres[which(DF$HighNoiseH36==1)],na.rm=1)
ObservedMean48H<-mean(DF$PPpres[which(DF$HighNoiseH48==1)],na.rm=1)

#3. Randomly draw PPpres to create a distribution
n<-10000
ExpectedMeanM<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$HighNoise,na.rm=TRUE),replace=FALSE)
  ExpectedMeanM[p]<-mean(DF$PPpres[random])
}

ExpectedMeanH<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$HighNoiseH1,na.rm=TRUE),replace=FALSE)
  ExpectedMeanH[p]<-mean(DF$PPpres[random])
}

ExpectedMean6H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$HighNoiseH6,na.rm=TRUE),replace=FALSE)
  ExpectedMean6H[p]<-mean(DF$PPpres[random])
}

ExpectedMean12H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$HighNoiseH12,na.rm=TRUE),replace=FALSE)
  ExpectedMean12H[p]<-mean(DF$PPpres[random])
}

ExpectedMean18H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$HighNoiseH18,na.rm=TRUE),replace=FALSE)
  ExpectedMean18H[p]<-mean(DF$PPpres[random])
}

ExpectedMean24H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$HighNoiseH24,na.rm=TRUE),replace=FALSE)
  ExpectedMean24H[p]<-mean(DF$PPpres[random])
}

ExpectedMean30H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$HighNoiseH30,na.rm=TRUE),replace=FALSE)
  ExpectedMean30H[p]<-mean(DF$PPpres[random])
}

ExpectedMean36H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$HighNoiseH36,na.rm=TRUE),replace=FALSE)
  ExpectedMean36H[p]<-mean(DF$PPpres[random])
}

ExpectedMean48H<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$HighNoiseH48,na.rm=TRUE),replace=FALSE)
  ExpectedMean48H[p]<-mean(DF$PPpres[random])
}

# Probability of observation
pMin<-length(which(ExpectedMeanM<=ObservedMeanM))/length(ExpectedMeanM)
pHour<-length(which(ExpectedMeanH<=ObservedMeanH))/length(ExpectedMeanH)
p6Hour<-length(which(ExpectedMean6H<=ObservedMean6H))/length(ExpectedMean6H)
p12Hour<-length(which(ExpectedMean12H<=ObservedMean12H))/length(ExpectedMean12H)
p18Hour<-length(which(ExpectedMean18H<=ObservedMean18H))/length(ExpectedMean18H)
pDay<-length(which(ExpectedMean24H<=ObservedMean24H))/length(ExpectedMean24H)
p30Hour<-length(which(ExpectedMean30H<=ObservedMean30H))/length(ExpectedMean30H)
p36Hour<-length(which(ExpectedMean36H<=ObservedMean36H))/length(ExpectedMean36H)
p2Day<-length(which(ExpectedMean48H<=ObservedMean48H))/length(ExpectedMean48H)

Time<-c(0,1,6,12,18,24,30,36,48)
Prob<-c(pMin,pHour,p6Hour,p12Hour,p18Hour,pDay,p30Hour,p36Hour,p2Day)
Expected<-c(mean(ExpectedMeanM),mean(ExpectedMeanH),mean(ExpectedMean6H),
            mean(ExpectedMean12H),mean(ExpectedMean18H),mean(ExpectedMean24H),mean(ExpectedMean30H),
            mean(ExpectedMean36H),mean(ExpectedMean48H))

Observed<-c(ObservedMeanM,ObservedMeanH,ObservedMean6H,
            ObservedMean12H,ObservedMean18H,ObservedMean24H,ObservedMean30H,
            ObservedMean36H,ObservedMean48H)

sig<-ifelse(Prob<0.05,'p<0.05','p>0.05')
SimulationDF<-data.frame(Time,Expected,Observed,Prob,sig)


DF10Min<-data.frame(ExpectedMean=ExpectedMeanM,Time=0)
DF1H<-data.frame(ExpectedMean=ExpectedMeanH,Time=1)
DF6H<-data.frame(ExpectedMean=ExpectedMean6H,Time=6)
DF12H<-data.frame(ExpectedMean=ExpectedMean12H,Time=12)
DF18H<-data.frame(ExpectedMean=ExpectedMean18H,Time=18)
DF24H<-data.frame(ExpectedMean=ExpectedMean24H,Time=24)
DF30H<-data.frame(ExpectedMean=ExpectedMean30H,Time=30)
DF36H<-data.frame(ExpectedMean=ExpectedMean36H,Time=36)
DF48H<-data.frame(ExpectedMean=ExpectedMean48H,Time=48)

DFperm<-rbind(DF10Min,DF1H,DF6H,DF12H,DF18H,DF24H,DF30H,DF36H,DF48H)

if(substr(Dep,1,2)=='DP'){fillcolor='#482878FF'}else{fillcolor="#20A387FF"}

ggplot()+ geom_violin(data=DFperm,aes(as.factor(Time),ExpectedMean))+
  geom_point(data=SimulationDF,aes(as.factor(Time),Observed,col='Observed',shape=sig,group=1),size=3)+
  geom_line(data=SimulationDF,aes(as.factor(Time),Observed,col='Observed'),group=1,linetype='dashed')+
  geom_point(data=SimulationDF,aes(as.factor(Time),Expected,col='Expected',group=1),size=1)+
  geom_line(data=SimulationDF,aes(as.factor(Time),Expected,col='Expected'),group=1)+
  ggtitle(paste0('Site ',substr(Dep,1,2),': Night ','\n Mean porpoise presence in 10 min bin following high noise'))+
  xlab('Time (hours)')+ylab('Expected Mean')+
  scale_shape_manual("",breaks=c('p<0.05','p>0.05'),values=c(8,20))+
  scale_color_manual("",breaks=c("Observed","Expected"),values=c(fillcolor,'gray'))+
  labs()+theme_bw()

setwd(savedir)
plotname=paste0(substr(Dep,1,2),'Night_Noise_Randomization_Summary.png')
ggsave(plotname,device = 'png',height = 4,width=6,units="in")
plotname=paste0(substr(Dep,1,2),'Night_Noise_Randomization_Summary.pdf')
ggsave(plotname,device = 'pdf',height = 4,width=6,units="in")


