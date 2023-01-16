#Create Dose Response Curve
#Porpoise echolocation in minute/hour/day/2 days following explosion
#DOES NOT ACCOUNT FOR CUMULATIVE EFFECTS OF SUBSEQUENT EXPLOSIONS

#Anne Simonis
#29 March 2022

library(ggplot2)
library(dplyr)
library(stringr)

savedir<-'F:/Analysis/Plots/Porpoise and Explosions/Dose-Response/'

#Load Explosion Data and Combine into One Dataframe
EXAll<-data.frame()
ExDir<-'F:/Analysis/Explosion Parameters/2022-01-27'
ExFiles<-dir(ExDir,pattern='Explosions.rda')
setwd(ExDir)
for(EX in 1:length(ExFiles)){
  load(ExFiles[EX])
  DetDF$Site<-substr(ExFiles[EX],1,2)
  if(EX==1){EXAll<-DetDF}else{EXAll<-rbind(EXAll,DetDF)}
}

#Load Porpoise Data and Combine into One Dataframe
PpAll<-data.frame()
PpDir<-'F:/Analysis/Detection Dataframes'
PpFiles<-dir(PpDir,pattern='.rda')
setwd(PpDir)
for(P in 1:length(PpFiles)){
  load(PpFiles[P])
  if(P==1){PpAll<-PPdf}else{PpAll<-rbind(PpAll,PPdf)}
}

#Add new columns to Explosion dataframe for Porpoise Presence 
EXAll$PPPres1Min<-NA
EXAll$PPPres60Min<-NA
EXAll$PPPres1day<-NA
EXAll$PPPres2day<-NA

for(p in 1:nrow(EXAll)){
 Ind<-which.max(PpAll$Site==EXAll$Site[p] & PpAll$MinuteBins>EXAll$hms[p])
 Ind60min<-which.max(PpAll$Site==EXAll$Site[p] & PpAll$MinuteBins>(EXAll$hms[p]+hours(1)))
 Ind1day<-which.max(PpAll$Site==EXAll$Site[p] & PpAll$MinuteBins>(EXAll$hms[p]+days(1)))
 Ind2day<-which.max(PpAll$Site==EXAll$Site[p] & PpAll$MinuteBins>(EXAll$hms[p]+days(2)))
 EXAll$PPPres1Min[p]<-PpAll$PPPres[Ind] # 1 minute after
 EXAll$PPPres60Min[p]<-mean(PpAll$PPPres[Ind:Ind60min]) # Average of 60 minutes after
 EXAll$PPPres1day[p]<-mean(PpAll$PPPres[Ind:Ind1day]) # Average of 60 minutes after
 EXAll$PPPres2day[p]<-mean(PpAll$PPPres[Ind:Ind2day]) # Average of 60 minutes after
}

# 
# #Remove instances where explosions were followed by other explosions
# #If next explosion occurred within 1 hour of previous, omit first 
# for(r in 1:(nrow(EXAll)-1)){
#   if(abs(difftime(EXAll$hms[r],EXAll$hms[r+1],units="hours"))<hours(1)){
#     EXAll$PPPres60Min[r]<-NA
#   }}


#dose response curve
#All Sites combined
#1 Minute
ggplot(EXAll,aes(SELwHF,PPPres1Min))+geom_smooth()+theme_bw()+
  ylab('Porpoise Presence')+xlab('Sound Exposure Level (HF weighted)')+
  ggtitle('Dose ResponsF: HF weighted SEL at All Sites \n 1 minute after explosion')

#save plot
filename<-paste0(savedir,'/','DoseResponse_1min_AllSites','.jpeg')
ggsave(filename)

#1 Hour
ggplot(EXAll,aes(SELwHF,PPPres60Min))+geom_smooth()+theme_bw()+
  ylab('Porpoise Presence')+xlab('Sound Exposure Level (HF weighted)')+
  ggtitle('Dose ResponsF: HF weighted SEL at All Sites \n 1 Hour after explosion')

#save plot
filename<-paste0(savedir,'/','DoseResponse_1Hour_AllSites','.jpeg')
ggsave(filename)


#Individual Plots
#1 Minute
ggplot(EXAll,aes(SELwHF,PPPres1Min))+geom_smooth()+theme_bw()+
  ylab('Porpoise Presence')+xlab('Sound Exposure Level (HF weighted)')+
  facet_grid(Site~.)+geom_point()+
  ggtitle('Dose ResponsF: HF weighted SEL at All Sites \n 1 minute after explosion')

#save plot
filename<-paste0(savedir,'/','DoseResponse_1min_SepSites','.jpeg')
ggsave(filename)

#1 Hour
ggplot(EXAll,aes(SELwHF,PPPres60Min))+geom_smooth()+theme_bw()+
  ylab('Porpoise Presence')+xlab('Sound Exposure Level (HF weighted)')+
  facet_grid(Site~.)+geom_point()+
  ggtitle('Dose ResponsF: HF weighted SEL at All Sites \n 1 hour after explosion')

#save plot
filename<-paste0(savedir,'/','DoseResponse_1Hour_SepSites','.jpeg')
ggsave(filename)
