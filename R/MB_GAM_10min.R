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
################################################################################
##GAMS##

#Define formulas
##NOTE: 
#When included, the variables 'EXsum10', 'SELcum', and 'ImpMax' produce 
#errors about too few covariate combinations, so I set k=2 and let the model 
#increase to the minimum knots possible.  

#nuisance variables only
F1<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10)

F2<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
                             s(BB_16000.48000)) 

F3<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
              +s(EXsum10,k=2))

F4<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+PPpres10+ 
              s(BB_16000.48000)+s(EXsum10,k=2))
##mixed model formulas
F1mm<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc"))
F2mm<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+ 
              s(BB_16000.48000)) 
F3mm<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+ 
              +s(EXsum10,k=2))
F4mm<-formula(PPpres~s(MinAfterSunset)+s(LIllum,bs="cc")+ 
              s(BB_16000.48000)+s(EXsum10,k=2))

#Create Models
M1<-gam(F1,family=binomial,data=SB,method = "REML",bs="ts")
M2<-gam(F2,family=binomial,data=SB,method = "REML",bs="ts" )
M3<-gam(F3,family=binomial,data=SB,method = "REML",bs="ts" )
M4<-gam(F4,family=binomial,data=SB,method = "REML",bs="ts" )

# #GAMM
# correlation structure grouped by night
M1mm<-gamm(F1mm,family=binomial,data=SB,method = "REML",correlation = corARMA(form=~1 | NightCount,p=2))
M2mm<-gamm(F2mm,family=binomial,data=SB,method = "REML",correlation = corARMA(form=~1 | NightCount,p=2))
M3mm<-gamm(F3mm,family=binomial,data=SB,method = "REML",correlation = corARMA(form=~1 | NightCount,p=2))
M4mm<-gamm(F4mm,family=binomial,data=SB,method = "REML",correlation = corARMA(form=~1 | NightCount,p=2))
beep()

AIC(M1mm$lme,M2mm$lme,M3mm$lme,M4mm$lme)

plot(M4mm$gam,trans=function(x)exp(x)/(1+exp(x)),se=1,shade=T,
     pages=1,scale=T,all.terms=T,rug=TRUE,ylim=c(0,1))


#PLOTS and Model Output
#Save model smooths and summary to file 
setwd(savedir)

SB_GAMName<-paste(Dep,'_GAM_10min','.pdf',sep="")
SB_GAMMName<-paste(Dep,'_GAMM_10min','.pdf',sep="")
SB_TextName<-paste(Dep,'_10min','.txt',sep="")

pdf(SB_GAMName,10,10)
plot(M1,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
plot(M2,shade=T,scale=-1,pages=1,all.terms=T,rug=TRUE)
dev.off()

screenreg(list(M1,M2),single.row=TRUE,
          custom.model.names=c('SB_nuisance','SB_all'),file="SB_GAM_summary.doc")


pdf(SB_GAMMName, width=10, height=10,useDingbats=FALSE)
plot(M3$gam,trans=function(x)exp(x)/(1+exp(x)),se=1,shade=T,
     pages=1,scale=T,all.terms=T,rug=TRUE,ylim=c(-1,1))
dev.off()

summary(M3$gam)

