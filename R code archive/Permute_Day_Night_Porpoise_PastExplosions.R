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
DFDir<-'D:/MB Backup/Analysis/Full Dataframes'
savedir<-'D:/MB Backup/Analysis/Plots/Permutation'

ModelScale<-'10min'
files<-dir(path=DFDir,pattern=ModelScale)
setwd(DFDir)

Dep<-'SB: Aug-Sep 2019'
file<-'SB_Permutation_PastExplosions_2May2022.pdf'


load(files[2])
DF<-DF10
DF$Month<-month(DF$interval)
DF<-filter(DF,Month %in% c(8,9))

#Introduce time lag for explosions in previous 10 min, 1 hour, 24 hours (144 bins)
rollsum_6<-tibbletime::rollify(sum,window=6)
rollsum_36<-tibbletime::rollify(sum,window=36) #6 hours
rollsum_72<-tibbletime::rollify(sum,window=72) #12 hours
rollsum_108<-tibbletime::rollify(sum,window=108) #18 hours
rollsum_144<-tibbletime::rollify(sum,window=144) #24 Hours
rollsum_180<-tibbletime::rollify(sum,window=180) #30 Hours
rollsum_216<-tibbletime::rollify(sum,window=216) #36 Hours
rollsum_288<-tibbletime::rollify(sum,window=288)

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

ExpectedMean2D<-rep(NA,n)
for(p in 1:n){
  random<-sample(1:nrow(DF),sum(DF$ExPres2Day,na.rm=TRUE),replace=FALSE)
  ExpectedMean2D[p]<-mean(DF$PPpres[random])
}

# #Put it in a dataframe for ggplot
# PermMin<-data.frame(ExpectedMeanM)
# PermHour<-data.frame(ExpectedMeanH)
# Perm6Hours<-data.frame(ExpectedMean6H)
# Perm12Hours<-data.frame(ExpectedMean12H)
# Perm18Hours<-data.frame(ExpectedMean18H)
# PermDay<-data.frame(ExpectedMeanD)
# Perm30Hour<-data.frame(ExpectedMean30H)
# Perm36Hour<-data.frame(ExpectedMean36H)
# Perm2Day<-data.frame(ExpectedMean2D)

# Probability of observation
pMin<-length(which(ExpectedMeanM<=ObservedMeanM))/length(ExpectedMeanM)
pHour<-length(which(ExpectedMeanH<=ObservedMeanH))/length(ExpectedMeanH)
p6Hour<-length(which(ExpectedMean6H<=ObservedMean6H))/length(ExpectedMean6H)
p12Hour<-length(which(ExpectedMean12H<=ObservedMean12H))/length(ExpectedMean12H)
p18Hour<-length(which(ExpectedMean18H<=ObservedMean18H))/length(ExpectedMean18H)
pDay<-length(which(ExpectedMeanD<=ObservedMeanD))/length(ExpectedMeanD)
p30Hour<-length(which(ExpectedMean30H<=ObservedMean30H))/length(ExpectedMean30H)
p36Hour<-length(which(ExpectedMean36H<=ObservedMean36H))/length(ExpectedMean36H)
p2Day<-length(which(ExpectedMean2D<=ObservedMean2D))/length(ExpectedMean2D)

# # 4. PLOT
# setwd(savedir)
# annotationM <- annotation_custom(grid::textGrob(label = paste('p=',pMin,sep=""),
#                                                 x = unit(.3, "npc"), y = unit(0.7, "npc"),
#                                                 gp = grid::gpar(size=12),just="right"))
# 
# annotationMO <- annotation_custom(grid::textGrob(label = paste('Observed:', round(ObservedMeanM,2),sep=" "),
#                                                 x = unit(.3, "npc"), y = unit(0.9, "npc"),
#                                                 gp = grid::gpar(size=12),just="right"))
# annotationME <- annotation_custom(grid::textGrob(label = paste('Expected:', round(mean(ExpectedMeanM),2),sep=" "),
#                                   x = unit(.3, "npc"), y = unit(0.8, "npc"),
#                                   gp = grid::gpar(size=12),just="right"))
# 
# annotationH <- annotation_custom(grid::textGrob(label = paste('p=',pHour,sep=""),
#                                                 x = unit(.3, "npc"), y = unit(0.7, "npc"),
#                                                 gp = grid::gpar(size=12),just="right"))
# annotationHO <- annotation_custom(grid::textGrob(label = paste('Observed:', round(ObservedMeanH,2),sep=" "),
#                                                  x = unit(.3, "npc"), y = unit(0.9, "npc"),
#                                                  gp = grid::gpar(size=12),just="right"))
# annotationHE <- annotation_custom(grid::textGrob(label = paste('Expected:', round(mean(ExpectedMeanH),2),sep=" "),
#                                                  x = unit(.3, "npc"), y = unit(0.8, "npc"),
#                                                  gp = grid::gpar(size=12),just="right"))
# 
# annotationD <- annotation_custom(grid::textGrob(label = paste('p=',pDay,sep=""),
#                                                 x = unit(.3, "npc"), y = unit(0.7, "npc"),
#                                                 gp = grid::gpar(size=12),just="right"))
# annotationDO <- annotation_custom(grid::textGrob(label = paste('Observed:', round(ObservedMeanD,2),sep=" "),
#                                                  x = unit(.3, "npc"), y = unit(0.9, "npc"),
#                                                  gp = grid::gpar(size=12),just="right"))
# annotationDE <- annotation_custom(grid::textGrob(label = paste('Expected:', round(mean(ExpectedMeanD),2),sep=" "),
#                                                  x = unit(.3, "npc"), y = unit(0.8, "npc"),
#                                                  gp = grid::gpar(size=12),just="right"))
# #30 hour
# annotation30H <- annotation_custom(grid::textGrob(label = paste('p=',p30Hour,sep=""),
#                                                 x = unit(.3, "npc"), y = unit(0.7, "npc"),
#                                                 gp = grid::gpar(size=12),just="right"))
# annotation30HO <- annotation_custom(grid::textGrob(label = paste('Observed:', round(ObservedMean30H,2),sep=" "),
#                                                  x = unit(.3, "npc"), y = unit(0.9, "npc"),
#                                                  gp = grid::gpar(size=12),just="right"))
# annotation30HE <- annotation_custom(grid::textGrob(label = paste('Expected:', round(mean(ExpectedMean30H),2),sep=" "),
#                                                  x = unit(.3, "npc"), y = unit(0.8, "npc"),
#                                                  gp = grid::gpar(size=12),just="right"))
# #36 hour
# annotation36H <- annotation_custom(grid::textGrob(label = paste('p=',p36Hour,sep=""),
#                                                   x = unit(.3, "npc"), y = unit(0.7, "npc"),
#                                                   gp = grid::gpar(size=12),just="right"))
# annotation36HO <- annotation_custom(grid::textGrob(label = paste('Observed:', round(ObservedMean36H,2),sep=" "),
#                                                    x = unit(.3, "npc"), y = unit(0.9, "npc"),
#                                                    gp = grid::gpar(size=12),just="right"))
# annotation36HE <- annotation_custom(grid::textGrob(label = paste('Expected:', round(mean(ExpectedMean36H),2),sep=" "),
#                                                    x = unit(.3, "npc"), y = unit(0.8, "npc"),
#                                                    gp = grid::gpar(size=12),just="right"))
# 
# annotation2D <- annotation_custom(grid::textGrob(label = paste('p=',p2Day,sep=""),
#                                                 x = unit(.3, "npc"), y = unit(0.7, "npc"),
#                                                 gp = grid::gpar(size=12),just="right"))
# annotation2DO <- annotation_custom(grid::textGrob(label = paste('Observed:', round(ObservedMean2D,2),sep=" "),
#                                                  x = unit(.3, "npc"), y = unit(0.9, "npc"),
#                                                  gp = grid::gpar(size=12),just="right"))
# annotation2DE <- annotation_custom(grid::textGrob(label = paste('Expected:', round(mean(ExpectedMean2D),2),sep=" "),
#                                                  x = unit(.3, "npc"), y = unit(0.8, "npc"),
#                                                  gp = grid::gpar(size=12),just="right"))
# 
# # xlow = min(c(min(ExpectedMeanH),ObservedMeanH))
# # xhigh = max(c(max(ExpectedMeanH),ObservedMeanH))
# 
# PermMin$Site<-factor(substr(Dep,1,2),levels=c('DP','SB'))
# PermHour$Site<-factor(substr(Dep,1,2),levels=c('DP','SB'))
# Perm6Hours$Site<-factor(substr(Dep,1,2),levels=c('DP','SB'))
# Perm12Hours$Site<-factor(substr(Dep,1,2),levels=c('DP','SB'))
# Perm18Hours$Site<-factor(substr(Dep,1,2),levels=c('DP','SB'))
# PermDay$Site<-factor(substr(Dep,1,2),levels=c('DP','SB'))
# Perm30Hour$Site<-factor(substr(Dep,1,2),levels=c('DP','SB'))
# Perm36Hour$Site<-factor(substr(Dep,1,2),levels=c('DP','SB'))
# Perm2Day$Site<-factor(substr(Dep,1,2),levels=c('DP','SB'))
# 
# if(substr(Dep,1,2)=='DP'){fillcolor='#482878FF'}else{fillcolor="#20A387FF"}
# 
# MinPlot<-ggplot(PermMin,aes(ExpectedMeanM))+geom_histogram(bins=35,aes(fill=factor(Site)),color="white",size=0.5)+xlab('Average Porpoise Presence per 10 min')+
#   ggtitle(Dep,"\n 10 min")+
#   geom_point(aes(x=ObservedMeanM,y=70),shape=25,cex=5,bg = "black",color="white")+annotationM+annotationMO+annotationME+
#   theme_classic()+theme(plot.subtitle=element_text(size=12, face="bold", color="black"))+
#   theme(legend.position = "none")+scale_fill_manual(values=fillcolor)+xlim(c(0,.7))
# 
# HourPlot<-ggplot(PermHour,aes(ExpectedMeanH))+geom_histogram(bins=80,aes(fill=factor(Site)),color="white",size=0.5)+xlab('Average Porpoise Presence per 10 min')+
#   ggtitle("   ","\n 1 hour")+
#   geom_point(aes(x=ObservedMeanH,y=70),shape=25,cex=5,bg = "black",color="white")+annotationH+annotationHO+annotationHE+
#   theme_classic()+theme(plot.subtitle=element_text(size=12, face="bold", color="black"),legend.position = "none")+
#   scale_fill_manual(values=fillcolor)+xlim(c(0,.7))
# 
# DayPlot<-ggplot(PermDay,aes(ExpectedMeanD))+geom_histogram(bins=80,aes(fill=factor(Site)),color="white",size=0.5)+xlab('Average Porpoise Presence per 10 min')+
#   ggtitle("    ","\n 24 hours")+
#   geom_point(aes(x=ObservedMeanD,y=70),shape=25,cex=5,bg = "black",color="white")+annotationD+annotationDO+annotationDE+
#   theme_classic()+theme(plot.subtitle=element_text(size=12, face="bold", color="black"),legend.position = "none")+
#   scale_fill_manual(values=fillcolor)+xlim(c(0,.7))
# 
# Hour30Plot<-ggplot(Perm30Hour,aes(ExpectedMean30H))+geom_histogram(bins=80,aes(fill=factor(Site)),color="white",size=0.5)+xlab('Average Porpoise Presence per 10 min')+
#   ggtitle("    ","\n 30 hours")+
#   geom_point(aes(x=ObservedMean30H,y=70),shape=25,cex=5,bg = "black",color="white")+annotation30H+annotation30HO+annotation30HE+
#   theme_classic()+theme(plot.subtitle=element_text(size=12, face="bold", color="black"),legend.position = "none")+
#   scale_fill_manual(values=fillcolor)+xlim(c(0,.7))
# 
# Hour36Plot<-ggplot(Perm36Hour,aes(ExpectedMean36H))+geom_histogram(bins=80,aes(fill=factor(Site)),color="white",size=0.5)+xlab('Average Porpoise Presence per 10 min')+
#   ggtitle("    ","\n 36 hours")+
#   geom_point(aes(x=ObservedMean36H,y=70),shape=25,cex=5,bg = "black",color="white")+annotation36H+annotation36HO+annotation36HE+
#   theme_classic()+theme(plot.subtitle=element_text(size=12, face="bold", color="black"),legend.position = "none")+
#   scale_fill_manual(values=fillcolor)+xlim(c(0,.7))
# 
# Day2Plot<-ggplot(Perm2Day,aes(ExpectedMean2D))+geom_histogram(bins=80,aes(fill=factor(Site)),color="white",size=0.5)+xlab('Average Porpoise Presence per 10 min')+
#   ggtitle("    ","\n 48 hours")+
#   geom_point(aes(x=ObservedMean2D,y=70),shape=25,cex=5,bg = "black",color="white")+annotation2D+annotation2DO+annotation2DE+
#   theme_classic()+theme(plot.subtitle=element_text(size=12, face="bold", color="black"),legend.position = "none")+
#   scale_fill_manual(values=fillcolor)+xlim(c(0,.7))

# setwd(savedir)
# pdf(file,7,14,onefile = TRUE)
# grid.arrange(MinPlot,HourPlot,DayPlot,Hour30Plot,Hour36Plot,Day2Plot,nrow=6)
# dev.off()
# # 
# beep()


Time<-c(0,1,6,12,18,24,30,36,48)
Prob<-c(pMin,pHour,p6Hour,p12Hour,p18Hour,pDay,p30Hour,p36Hour,p2Day)
Expected<-c(mean(ExpectedMeanM),mean(ExpectedMeanH),mean(ExpectedMean6H),
            mean(ExpectedMean12H),mean(ExpectedMean18H),mean(ExpectedMeanD),mean(ExpectedMean30H),
            mean(ExpectedMean36H),mean(ExpectedMean2D))

Observed<-c(ObservedMeanM,ObservedMeanH,ObservedMean6H,
            ObservedMean12H,ObservedMean18H,ObservedMeanD,ObservedMean30H,
            ObservedMean36H,ObservedMean2D)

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
DF48H<-data.frame(ExpectedMean=ExpectedMean2D,Time=48)

DF<-rbind(DF10Min,DF1H,DF6H,DF12H,DF18H,DF24H,DF30H,DF36H,DF48H)

if(substr(Dep,1,2)=='DP'){fillcolor='#482878FF'}else{fillcolor="#20A387FF"}

ggplot()+ geom_violin(data=DF,aes(as.factor(Time),ExpectedMean))+
  geom_point(data=SimulationDF,aes(as.factor(Time),Observed,col='Observed',shape=sig,group=1),size=3)+
  geom_line(data=SimulationDF,aes(as.factor(Time),Observed,col='Observed'),group=1)+
  geom_point(data=SimulationDF,aes(as.factor(Time),Expected,col='Expected',group=1),size=1)+
  geom_line(data=SimulationDF,aes(as.factor(Time),Expected,col='Expected'),group=1)+
  ggtitle(paste0('Site ',substr(Dep,1,2),': Night ','\n Mean porpoise presence in 10 min bin following explosions'))+
  xlab('Time (hours)')+ylab('Expected Mean')+
  scale_shape_manual("",breaks=c('p<0.05','p>0.05'),values=c(8,20))+
  scale_color_manual("",breaks=c("Observed","Expected"),values=c(fillcolor,'gray'))+
  labs()+theme_bw()

setwd(savedir)
plotname=paste0(substr(Dep,1,2),'Night_Randomization_Summary.png')
ggsave(plotname,device = 'png',height = 4,width=6,units="in")


# 
# setwd('F:/Analysis/Plots/Porpoise and Explosions')
# #Plot Number of explosions in past 48 hours with hourly porpoise presence
# EXPlot<-ggplot(DF,aes(interval,EXsumPrev2Day))+geom_smooth()+theme_minimal()+geom_point()+ggtitle('Explosions in previous 48 hours')
# PPPlot<-ggplot(DF,aes(interval,PPMeanHour))+geom_smooth()+theme_minimal()+ggtitle('Average hourly porpoise presence')
# 
# pdfname<-paste(Dep,'_EX_Past48h_w_HourlyPorp.pdf')
# pdf(pdfname,8,5)
# grid.arrange(EXPlot,PPPlot,nrow=2)
# dev.off()
# 
# #Put plots from both sites into one pdf
# MinPlotDP<-MinPlot
# HourPlotDP<-HourPlot
# DayPlotDP<-DayPlot
# Hour36PlotDP<-Hour36Plot
# Day2PlotDP<-Day2Plot
# 
# 
# setwd(savedir)
# pdf('BothSites_Permutation_PastExplosions_28April2022.pdf',12,12,onefile = TRUE)	
# grid.arrange(MinPlotDP,MinPlot,HourPlotDP,HourPlot,DayPlotDP,DayPlot,Hour36PlotDP,Hour36Plot,Day2PlotDP,Day2Plot,nrow=5)
# dev.off()
