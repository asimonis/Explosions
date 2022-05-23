
library(suncalc)
library(beepr)
library(rfPermute)
library(dplyr)
library(lubridate)

#Random Forest based on presence of explosions last night, 2 nights ago, time since last explosion, cumulative explosions, broadband noise
DFDir<-'G:/Analysis/Full Dataframes'
savedir<-'G:/Analysis/Random Forest'

setwd(DFDir)

load('DP_SB_Dataframe.rda')

Dep<-'SB'

DF$Month<-month(DF$interval)
DF$Date<-as.Date(DF$interval,tz="America/Los_Angeles")
DF<-filter(DF,Month %in% c(8,9))
DF<-filter(DF,Site==Dep)

#Label explosion characteristics as 0 during times without explosions
DF$SELcum<-ifelse(is.na(DF$SELcum),0,DF$SELcum)
DF$ImpMax<-ifelse(is.na(DF$ImpMax),0,DF$ImpMax)

#Define presence of porpoises over previous hour
rollsum_6<-tibbletime::rollify(sum,window=6)
DF$PPprevHour<-ifelse(rollsum_6(dplyr::lag(DF$PPpres,1))>0,1,0)

#Label nights and calculate cumulative sum of explosions over each night
startdate = as.POSIXct("2019-08-1", tz="America/Los_Angeles")
enddate = as.POSIXct("2020-09-30", tz="America/Los_Angeles")

DateSeq<-as.Date(seq(from=startdate,to=enddate,by="day"))
lat = 36.986333
lon = -122.199194
SunTimes<-getSunlightTimes(date = DateSeq, lat = lat, lon = lon,keep = c( "sunrise", "sunset"), tz = "America/Los_Angeles")

DF$NightCount<-NA
DF$EXcumsumNight<-NA
DF$MinAfterSunset<-NA

for(d in 1:nrow(SunTimes)){
  NightInd<-which(DF$interval>SunTimes$sunset[d] & DF$interval<SunTimes$sunrise[d+1])
  DF$NightCount[NightInd]<-d
  DF$EXcumsumNight[NightInd]<-cumsum(DF$EXsum[NightInd])
  DF$MinAfterSunset[NightInd] <- difftime(DF$interval[NightInd],SunTimes$sunset[d],units="min")
  }

#Keep daytime or nighttime values
DF<-filter(DF,Diel=="Night")

#Determine explosion presence on previous nights
EXDays<-DF %>% 
  group_by(NightCount)%>%
  summarize(EXpres=ifelse(sum(EXpres)>0,1,0))%>%
  filter(EXpres==1)

EXDays$EXPresYesterday<-EXDays$NightCount+1
EXDays$EXPres2DaysAgo<-EXDays$NightCount+2

DF$EXPresYesterday<- ifelse(DF$NightCount %in% c(EXDays$EXPresYesterday),1,0)
DF$EXPres2DaysAgo<- ifelse(DF$NightCount %in% c(EXDays$EXPres2DaysAgo),1,0)

#Only include observations where explosions occured in previous 8 hours
DF<-filter(DF,MinSinceEX<(8*60))


#RANDOM FOREST
response <- DF$PPM
high <- which(response==10)
absent <- which(response==0)

response[high] <- "Present"
response[absent] <- "Absent"

DF.new <- DF[c(absent,high),]

#include.covars <- which(names(DF)%in%
#                          c('PPprevHour','LIllum','Hour',
#                            'EXPres2DaysAgo','EXPresYesterday','EXsum10',
#                            'MinSinceEX','EXcumsumNight',
#                            'BB_16000.48000','BBbestMaxHour',
#                            'SELcum','ImpMax'))

include.covars <- which(names(DF.new)%in%
                          c('MinAfterSunset', 'BBbestMaxHour',
                            'EXsum10', 'BB_16000.48000', 
                            'MinSinceEX','EXcumsumNight',
                            'SELcum','ImpMax','LIllum'))

string.covars.used <- paste(names(DF.new)[include.covars], " + ", collapse="")

DF.model <- na.omit(DF.new)
DF.model$PPM[DF.model$PPM==0]="PPM=0"
DF.model$PPM[DF.model$PPM==10]="PPM=10"
DF.model$PPM <- as.factor(DF.model$PPM)

# create balanced sample sizes of response for tree construction to avoid biases associated with imbalanced data
sampsize <- balancedSampsize(DF.model$PPM)

## set seed for reproducibality

set.seed(123)

## create balanced sample size random forest model
RF.model.PA <- rfPermute(DF.model$PPM ~ ., DF.model[,include.covars], ntree=1000)
RF.model.PA
## Variables used:
string.covars.used

beep()

setwd(savedir)
pdf(paste(Dep," Seal_Bombs_EXNightOnly ", string.covars.used, ".pdf", sep=""), width=14, height=10)
plotImportance(RF.model.PA)
plotTrace(RF.model.PA)
plotImpPreds(RF.model.PA, DF.model, "PPM")
plotPredictedProbs(RF.model.PA)
dev.off()

print(classPriors(RF.model.PA, sampsize=sampsize))

save.image(paste(Dep," Seal_Bombs_EXNightOnly ", string.covars.used, ".RData", sep=""))
