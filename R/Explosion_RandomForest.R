#Create Random Forest classifier for manually labeled explosion detections (True/False)
#Anne Simonis
#2022-Sep-08

library(beepr)
library(rfPermute)
library(dplyr)

#Random Forest based on explosion parameters 
DFDir<-'E:/Analysis/Explosion Parameters/2022-09-08'
savedir<-'E:/Analysis/Random Forest/Explosions/'
dir.create(savedir)

setwd(DFDir)

load('SB01_Explosions.rda')
SB01<-DetDF

load('SB02_Explosions.rda')
SB02<-DetDF

load('DP01_Explosions.rda')
DP01<-DetDF

load('DP02_Explosions.rda')
DP02<-DetDF

load('SC01_Explosions.rda')
SC01<-DetDF



#Combine Dataframes
Dep<-'SB_DP_SC'
DetDF<-rbind(SB01,DP01,SB02,DP02,SC01)


setwd(savedir)


#RANDOM FOREST
covariate.list<-list(c('Dur90','PeakdB','PPdB','ImpdB','SELtime','BW_10dB',
                       'centerHz_10dB','BW_3dB','centerHz_3dB','PeakFreq'))


tictoc::tic()
for(c in 1:length(covariate.list)){
  
  include.covars <- which(names(DetDF)%in%
                            covariate.list[[c]])
  
  string.covars.used <- paste0(names(DetDF)[include.covars], sep="+", collapse="")
  
  DF.model <- na.omit(DetDF)
  DF.model$Decision <- as.factor(DF.model$Decision)
  
  # create balanced sample sizes of response for tree construction to avoid biases associated with imbalanced data
  sampsize <- balancedSampsize(DF.model$Decision)
  
  ## set seed for reproducibality
  
  set.seed(16)
  
  ## create balanced sample size random forest model
  RF.model.PA <- rfPermute(DF.model$Decision ~ ., DF.model[,include.covars], ntree=1000)
  RF.model.PA
  
  # ## Variables used:
  # string.covars.used
  
  # beep()
  
  pdf(paste(Dep,string.covars.used,".pdf"), width=14, height=10)
  plotImportance(RF.model.PA)
  plotTrace(RF.model.PA)
  plotImpPreds(RF.model.PA, DF.model, "Decision")
  plotPredictedProbs(RF.model.PA)
  dev.off()
  
  # print(classPriors(RF.model.PA, sampsize=sampsize))
  write.csv(confusionMatrix(RF.model.PA),file=paste(Dep, string.covars.used, ".csv", sep=""))
  save.image(paste(Dep, string.covars.used, ".RData", sep=""))
  
}
tictoc::toc()
beep()
