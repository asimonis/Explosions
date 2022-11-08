#Use GAMs to explore porpoise presence with explosions in Monterey Bay

#load packages
library(mgcv)
library(dplyr)
library(texreg)
library(beepr)
library(RSQLite)
library(lubridate)

################################################################################
#Load and prepare data
DFdir<-'C:/Users/anne.simonis.NMFS/Documents/GitHub/Explosions/data'
savedir<-'C:/Users/anne.simonis.NMFS/Documents/GitHub/Explosions/plots/GAMs'
Dep<-'SB'

#Load dataframe  
setwd(DFdir)
load('SB_10min_dataframe.rda')

#Add in dolphin events)
DriftDB<-'E:/Analysis/Databases/SB01_OdontoceteDetections_Events.sqlite3'
sqlite <- dbDriver("SQLite")
conn <- dbConnect(sqlite,DriftDB)
Events <- dbReadTable(conn, "Click_Detector_OfflineEvents")
Events <- filter(Events, eventType=="UO")
dbDisconnect(conn)
Events$UTC<-as.POSIXct(Events$UTC,tz="UTC")

Events$EventStartPDT<-NA
Events$EventStartPDT<-with_tz(Events$UTC,tz="America/Los_Angeles")

SB$TtPres<-0
SB$intervalEnd<-SB$interval + minutes(10)

for(i in 1:nrow(Events)){
  Ind<-which(SB$interval<=Events$EventStartPDT[i] & SB$intervalEnd>=Events$EventStartPDT[i])
  SB$TtPres[Ind]<-1
}

#Only consider data from August and September
SB<-filter(SB,Month %in% c(8,0))

#Define Porpoise Presence/Absence based on PPM 
SB$PPpres<-ifelse(SB$PPM>=7,1,0)
SB$EXpres<-as.factor(SB$EXpres)
SB$PPpres10<-dplyr::lag(SB$PPpres,1)
SB$PPpres10<-as.factor(SB$PPpres10)
SB$TtPres10<-as.factor(dplyr::lag(SB$TtPres,1)) #Tt clicks present in previous 10 

#Only consider nighttime data 
SB<-filter(SB,Diel=="Night")
################################################################################
##GAMS##

#Define formulas
##NOTE: 
#When included, the variables 'EXsum10', 'SELcum', and 'ImpMax' produce 
#errors about too few covariate combinations, so I set k=2 and let the model 
#increase to the minimum knots possible.  

#nuisance variables only
F1<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10)

F1a<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+TtPres10+PPpres10)

# F1b<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+s(WhistlePres10)+PPpres10)

F2<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
                             s(BBbestMed10)) 

F3<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
              +s(EXsum10,k=2))

F4<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
              s(BBbestMed10)+s(EXsum10,k=2))

F4a<-formula(PPpres~s(MinAfterSunset)+TtPres10+PPpres10+ 
              s(BBbestMed10)+s(EXsum10,k=2))

#Create Models
M1<-gam(F1,family=binomial,data=SB,method = "REML",bs="ts")
M1a<-gam(F1a,family=binomial,data=SB,method = "REML",bs="ts")
# M1b<-gam(F1,family=binomial,data=SB,method = "REML",bs="ts")
M2<-gam(F2,family=binomial,data=SB,method = "REML",bs="ts" )
M3<-gam(F3,family=binomial,data=SB,method = "REML",bs="ts" )
M4<-gam(F4,family=binomial,data=SB,method = "REML",bs="ts" )
M4a<-gam(F4a,family=binomial,data=SB,method = "REML",bs="ts" )

AIC(M1,M1a,M2,M3,M4,M4a)

#PLOTS and Model Output
#Save model smooths and summary to file 
setwd(savedir)

SB_GAMName<-paste(Dep,'_GAM_10min_',Sys.Date(),'.pdf',sep="")
# SB_GAMMName<-paste(Dep,'_GAMM_10min','.pdf',sep="")
SB_TextName<-paste(Dep,'_10min_',Sys.Date(),'.txt',sep="")

pdf(SB_GAMName,10,10)
plot(M1,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M1a,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M2,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M3,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M4,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M4a,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
dev.off()

screenreg(list(M1,M1a,M2,M3,M4,M4a),
          single.row=TRUE,
          custom.model.names=c('SB_nuisance','SB_nuisance+Tt',
                               'SB_noise','SB_explosions','SB_all','SB_all+Tt'),
          file=paste0("SB_GAM_summary_",Sys.Date(),".doc"))


####
Dep<-'DP'

#Load dataframe  
setwd(DFdir)
load('DP_10min_dataframe.rda')

#Only consider data from August and September
DP<-filter(DP,Month %in% c(8,9))

#Define Porpoise Presence/Absence based on PPM 
DP$PPpres<-ifelse(DP$PPM>=7,1,0)
DP$EXpres10<-as.factor(dplyr::lag(DP$EXpres,1))
DP$EXpres<-as.factor(DP$EXpres)
DP$PPpres10<-dplyr::lag(DP$PPpres,1)
DP$PPpres10<-as.factor(DP$PPpres10)

#Only consider nighttime data 
DP<-filter(DP,Diel=="Night")

#Define formulas
##NOTE: 
#When included, the variables 'EXsum10', 'SELcum', and 'ImpMax' produce 
#errors about too few covariate combinations, so I set k=2 and let the model 
#increase to the minimum knots possible.  

F1<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10)
F2<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
              s(BBbestMed10)) 
F3<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
              +EXpres10)
F4<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
              s(BBbestMed10)+EXpres10)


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
plot(M3dp,shade=T,scale=0,residuals = TRUE, pages=1,all.terms=T,rug=TRUE)
plot(M4dp,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
dev.off()

screenreg(list(M1dp,M2dp,M3dp,M4dp),single.row=TRUE,custom.model.names=c('DP_nuisance','DP_noise','DP_explosions','DP_all'),file=paste0("DP_GAM_summary_",Sys.Date(),".doc"))



