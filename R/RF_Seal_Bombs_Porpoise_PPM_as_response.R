
library(suncalc)
library(beepr)
library(rfPermute)
library(dplyr)
library(lubridate)

#Random Forest based on presence of explosions last night, 2 nights ago, time since last explosion, cumulative explosions, broadband noise
DFDir<-'G:/Analysis/Full Dataframes'
savedir<-'G:/Analysis/Random Forest/MinutesAfterSunset/Site SB'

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

#Define presence of porpoises over previous hour, and previous 10 minutes
rollsum_6<-tibbletime::rollify(sum,window=6)
DF$PPprevHour<-ifelse(rollsum_6(dplyr::lag(DF$PPpres,1))>0,1,0)

DF$PPpres10<-dplyr::lag(DF$PPpres,1)
DF$PPpres10<-as.factor(DF$PPpres10)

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

#Set maximum cap on MinSinceEX to 12 hours
DF$MinSinceEX<-ifelse(DF$MinSinceEX>(12*60),12*60,DF$MinSinceEX)

setwd(savedir)
#RANDOM FOREST
response <- DF$PPM
high <- which(response>=7)
absent <- which(response==0)

response[high] <- "Present"
response[absent] <- "Absent"

DF.new <- DF[c(absent,high),]

covariate.list<-list(c('BBbestMaxHour','BB_16000.48000'),
                     c('EXsum10','MinSinceEX','EXcumsumNight','SELcum','ImpMax'),
                     c('LIllum','MinAfterSunset','BBbestMaxHour','BB_16000.48000'),
                     c('LIllum','MinAfterSunset','EXsum10','MinSinceEX','EXcumsumNight','SELcum','ImpMax'),
                     c('LIllum','MinAfterSunset','BBbestMaxHour','BB_16000.48000','EXsum10','MinSinceEX','EXcumsumNight','SELcum','ImpMax'),
                     c('BBbestMaxHour','BB_16000.48000','EXsum10','MinSinceEX','EXcumsumNight','SELcum','ImpMax'),
                     c('LIllum','MinAfterSunset'))


tictoc::tic()
for(c in 1:length(covariate.list)){

  include.covars <- which(names(DF.new)%in%
                            covariate.list[[c]])

  string.covars.used <- paste0(names(DF.new)[include.covars], sep="+", collapse="")
  
  DF.model <- na.omit(DF.new)
  DF.model$PPpres[DF.model$PPM==0]<-'absent'
  DF.model$PPpres[DF.model$PPM>=5]<-'high'
  DF.model$PPpres <- as.factor(DF.model$PPpres)
  
  # create balanced sample sizes of response for tree construction to avoid biases associated with imbalanced data
  sampsize <- balancedSampsize(DF.model$PPpres)
  
  ## set seed for reproducibality
  
  set.seed(123)
  
  ## create balanced sample size random forest model
  RF.model.PA <- rfPermute(DF.model$PPpres ~ ., DF.model[,include.covars], ntree=1000)
  RF.model.PA
  
  # ## Variables used:
  # string.covars.used
  
   # beep()
  
  pdf(paste("DP_",string.covars.used,".pdf"), width=14, height=10)
  plotImportance(RF.model.PA)
  plotTrace(RF.model.PA)
  plotImpPreds(RF.model.PA, DF.model, "PPM")
  plotPredictedProbs(RF.model.PA)
  dev.off()
  
  # print(classPriors(RF.model.PA, sampsize=sampsize))
  write.csv(confusionMatrix(RF.model.PA),file=paste("DP_", string.covars.used, ".csv", sep=""))
  save.image(paste("DP_", string.covars.used, ".RData", sep=""))
  
}
tictoc::toc()
beep()
