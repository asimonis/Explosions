#Evaluate different random forest models 
library(ggplot2)
library(dplyr)
library(rfPermute)

# savedir<-'G:/Analysis/Random Forest/MinutesAfterSunset/Site DP Model by PPpres'
savedir<-'G:/Analysis/Random Forest/MinutesAfterSunset/Site SB'
# savedir<-'G:/Analysis/Random Forest/Models with Hour'
setwd(savedir)
RFiles<-dir(pattern='.RData')

details = file.info(RFiles)
Ind<-which(details$mtime>as.POSIXct("2022-06-16"))
RFiles<-RFiles[Ind]

Model<-NA
Covariates<-NA
Accuracy_Presence<-NA
Accuracy_Absence<-NA
Accuracy_Overall<-NA

for(w in 1:length(RFiles)){
  load(RFiles[w])
  Model[w]<-w
  Covariates[w]<-substring(RFiles[w],4,nchar(RFiles[w])-5)
  
  Conf<-confusionMatrix(RF.model.PA)
  
  Accuracy_Presence[w]<-Conf[2,3]
  Accuracy_Absence[w]<-  Conf[1,3]
  Accuracy_Overall[w]<-Conf[3,3]
  
}

# CovariateSummary<-c('Noise','Noise+Lunar','Lunar','Noise+Explosions','Noise+Explosions+Lunar','Explosions','Explosions+Lunar')
CovariateSummary<-c('Time + Lunar + Noise + Explosions','Time + Lunar + Noise','Time + Lunar + Explosions','Time + Lunar')


RF.results<-data.frame(Model,Covariates,CovariateSummary,
                       Accuracy_Presence,Accuracy_Absence,Accuracy_Overall)
#SB
# ggplot(RF.results,aes(Accuracy_Presence,Accuracy_Absence,label=CovariateSummary))+
#   geom_point()+geom_text(angle=45,nudge_x=1.5,nudge_y =3,size=3)+xlab('Accuracy for High Activity')+ylab('Accuracy for Absence')+
#   xlim(c(73,100))+ylim(c(0,100))+ggtitle('Time specified by MINUTES AFTER SUNSET')
ggplot(RF.results,aes(Accuracy_Presence,Accuracy_Absence,label=CovariateSummary))+
  geom_point()+geom_text(angle=45,nudge_x=0.1,nudge_y =0,size=3)+xlab('Accuracy for High Activity')+ylab('Accuracy for Absence')+
  xlim(c(80,88))+ylim(c(25,100))+ggtitle('Random Forest based on simplified parameters Seed=16')
      

 ggsave('SB_Plot_Model_Comparison_Simplified.jpeg')
       
# #DP
# ggplot(RF.results,aes(Accuracy_Presence,Accuracy_Absence,label=CovariateSummary))+
#   geom_point()+geom_text(angle=30,size=3,position=position_jitter(width=.3,height=.3))
# ggsave('SB_Plot_Model_Comparison_HOUR.jpeg')
       
       
       ####
      # Since the presence of explosions on the previous night and the night 
       # before are not significant, we can limit observations to the "night of" 
       # only, and set a max limit of 12 hours on the "time since the last explosion". 
       