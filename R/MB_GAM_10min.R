#Use GAMs to explore porpoise presence with explosions in Monterey Bay

#load packages
library(mgcv)
library(dplyr)
library(texreg)
library(beepr)

################################################################################
#Load and prepare data
DFdir<-'C:/Users/anne.simonis.NMFS/Documents/GitHub/Explosions/data'
savedir<-'C:/Users/anne.simonis.NMFS/Documents/GitHub/Explosions/plots/GAMs'
Dep<-'SB'

#Load dataframe  
setwd(DFdir)
load('SB_10min_dataframe.rda')

#Only consider data from August and September
SB<-filter(SB,Month %in% c(8,9))

#Only consider nighttime data 
SB<-filter(SB,Diel=="Night")

#Define Porpoise Presence/Absence based on PPM 
SB$PPpres<-ifelse(SB$PPM>=7,1,0)
SB$EXpres<-as.factor(SB$EXpres)
SB$PPpres10<-dplyr::lag(SB$PPpres,1)
SB$PPpres10<-as.factor(SB$PPpres10)
SB$TtPres10<-dplyr::lag(SB$TtPres,1) #number of whistles in previous I10


################################################################################
##GAMS##

#Define formulas
##NOTE: 
#When included, the variables 'EXsum10', 'SELcum', and 'ImpMax' produce 
#errors about too few covariate combinations, so I set k=2 and let the model 
#increase to the minimum knots possible.  

#nuisance variables only
F1<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10)

F1a<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+s(nWhistles10)+PPpres10)
F1b<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+s(WhistlePres10)+PPpres10)

F2<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
                             s(BBbestMed10)) 

F3<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
              +s(EXsum10,k=2))

F4<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
              s(BBbestMed10)+s(EXsum10,k=2))

#Create Models
M1<-gam(F1,family=binomial,data=SB,method = "REML",bs="ts")
M1a<-gam(F1,family=binomial,data=SB,method = "REML",bs="ts")
M1b<-gam(F1,family=binomial,data=SB,method = "REML",bs="ts")
M2<-gam(F2,family=binomial,data=SB,method = "REML",bs="ts" )
M3<-gam(F3,family=binomial,data=SB,method = "REML",bs="ts" )
M4<-gam(F4,family=binomial,data=SB,method = "REML",bs="ts" )
AIC(M1,M1a,M1b,M2,M3,M4)

#PLOTS and Model Output
#Save model smooths and summary to file 
setwd(savedir)

SB_GAMName<-paste(Dep,'_GAM_10min_',Sys.Date(),'.pdf',sep="")
# SB_GAMMName<-paste(Dep,'_GAMM_10min','.pdf',sep="")
SB_TextName<-paste(Dep,'_10min_',Sys.Date(),'.txt',sep="")

pdf(SB_GAMName,10,10)
plot(M1,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M2,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M3,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M4,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
dev.off()

screenreg(list(M1,M2,M3,M4),single.row=TRUE,custom.model.names=c('SB_nuisance','SB_noise','SB_explosions','SB_all'),file=paste0("SB_GAM_summary_",Sys.Date(),".doc"))


####
Dep<-'DP'

#Load dataframe  
setwd(DFdir)
load('DP_10min_dataframe.rda')

#Only consider data from August and September
DP<-filter(DP,Month %in% c(8,9))

#Only consider nighttime data 
DP<-filter(DP,Diel=="Night")

#Define Porpoise Presence/Absence based on PPM 
DP$PPpres<-ifelse(DP$PPM>=7,1,0)
DP$EXpres<-as.factor(DP$EXpres)
DP$PPpres10<-dplyr::lag(DP$PPpres,1)
DP$PPpres10<-as.factor(DP$PPpres10)

#Create Models
M1dp<-gam(F1,family=binomial,data=DP,method = "REML",bs="ts")
M2dp<-gam(F2,family=binomial,data=DP,method = "REML",bs="ts" )
M3dp<-gam(F3,family=binomial,data=DP,method = "REML",bs="ts" )
M4dp<-gam(F4,family=binomial,data=DP,method = "REML",bs="ts" )
AIC(M1dp,M2dp,M3dp,M4dp)

#PLOTS and Model Output
#Save model smooths and summary to file 
setwd(savedir)

DP_GAMName<-paste(Dep,'_GAM_10min_',Sys.Date(),'.pdf',sep="")
DP_TextName<-paste(Dep,'_10min_',Sys.Date(),'.txt',sep="")

pdf(DP_GAMName,10,10)
plot(M1dp,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M2dp,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M3dp,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M3dp,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
dev.off()

screenreg(list(M1dp,M2dp,M3dp,M4dp),single.row=TRUE,custom.model.names=c('DP_nuisance','DP_noise','DP_explosions','DP_all'),file=paste0("DP_GAM_summary_",Sys.Date(),".doc"))



