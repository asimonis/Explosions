#Calculate Cumulative SEL over 1 hour and 24 hour periods
#24 hour periods = noon to noon
#Anne Simonis
#31 March 2022

library(dplyr)
library(lubridate)
library(ggplot2)

load('E:/Analysis/Full Dataframes/DP_SB_Dataframe.rda')

#Group by Site
#Calculate cumulative SEL per hour
# SELcum<-10*log10(sum(10^(SELdB/10)))
DF$Date<-as.Date(DF$interval)

CumHour<-DF %>% 
  select(Site,Date,Hour,SELcum,PPpres)%>%
  filter(!is.na(SELcum))%>%
  group_by(Site,Date,Hour)%>%
  summarize(SELcumHour = 10*log10(sum(10^(SELcum/10))))


#Exposure Period (24 hours) starting/ending at noon each day
#Create sequence of start/end times starting at noon PDT (Noon PDT = 19:00 UTC)
StartDate<-as.POSIXct(paste(min(DF$Date),"19:00"),format="%Y-%m-%d %H:%M",tz="UTC")
EndDate<-as.POSIXct(paste(max(DF$Date),"19:00"),format="%Y-%m-%d %H:%M",tz="UTC")
ExposureDates<-seq(StartDate,EndDate, by="24 hours")

#Assign each value to a 24-hour Exposure Period
CumHour$DateTime<-as.POSIXct(paste(CumHour$Date,CumHour$Hour),format="%Y-%m-%d %H",tz="UTC")

CumHour$ExpP24<-NA
CumHour$ExpP24Date<-NA

for(t in 2:length(ExposureDates)){
  Ind<-which(CumHour$DateTime>ExposureDates[t-1]& CumHour$DateTime<ExposureDates[t])
  if(length(Ind)<1){next}
  CumHour$ExpP24[Ind]<-t
}

#Cumulative SEL over 24 hours
Cum24<-CumHour %>%
  group_by(Site,ExpP24)%>%
  summarize(SELcum24 = 10*log10(sum(10^(SELcumHour/10))))







# #Add Time Lags (DOESN'T WORK FOR CUMULATIVE DF BECAUSE PREVIOUS ROW IS NOT PREVIOUS HOUR)
# CumHour<-transform(CumHour,lag1 = dplyr::lag(SELcumHour,1),lag2 = dplyr::lag(SELcumHour,2))
# Cum24<-transform(Cum24,lag1 = dplyr::lag(SELcum24,1),lag2 = dplyr::lag(SELcum24,2))
# 
# #Plot Hourly Porpoise activity based on previous hour
# ggplot(CumHour,aes(lag1,PPHour))+geom_smooth()+facet_grid(Site~.)+geom_point()
# ggplot(CumHour,aes(SELcumHour,PPHour))+geom_smooth()+facet_grid(Site~.)+geom_point()





