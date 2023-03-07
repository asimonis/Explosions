#Required packages
library(mgcv)
library(lunar)
library(lubridate)
library(ggplot2)
library(ggnewscale)
library(chron)
library(scales)
library(here)
library(dplyr)

DFDir<-here('data','full dataframes')
savedir<-here('plots','porpoise_explosion')
ModelScale<-'10min'

#Combine site data into a single dataframe
DF<-data.frame()
files<-dir(path=DFDir,pattern=ModelScale)
setwd(DFDir)
lapply(files,load,envir = .GlobalEnv)

DP01<-DP01 %>%
  select(interval,PPpres,Site,Diel,EXpres)
DP02<-DP02 %>%
  select(interval,PPpres,Site,Diel,EXpres)
SB01<-SB01 %>%
  select(interval,PPpres,Site,Diel,EXpres)
SB02<-SB02 %>%
  select(interval,PPpres,Site,Diel,EXpres)
MA<-MA%>%
  select(interval,PPpres,Site,Diel,EXpres)
SC<-SC%>%
  select(interval,PPpres,Site,Diel,EXpres)
PP<-PP%>%
  select(interval,PPpres,Site,Diel,EXpres)

DF<-rbind(DP01,DP02,SB01,SB02,MA,SC,PP) 
#Trick for plotting
DF$localtime<-strftime(DF$interval,format="%H:%M")
DF$localDateTime<-as.POSIXct(DF$localtime,format="%H:%M") #Trick for plotting
DF$Date<-as.Date(DF$interval)
DF$Site<-factor(DF$Site,levels=c('DP','SC','SB','MA','PP'))

setwd(savedir)
pdf(file=paste0('Diel_Porpoise_Explosions_AllSites_',Sys.Date(),'.pdf'),8,5)
ggplot(DF,aes(localDateTime,Date))+
  geom_tile(aes(fill=factor(Diel)))+scale_fill_manual(values=c("Day"="white","Night"="#9E9E9E50"))+
  new_scale("fill")+
  geom_tile(aes(fill=factor(PPpres)))+
  scale_fill_manual("Porpoise",values=c("0"='transparent',"1"="dodgerblue4"))+
  facet_grid(~Site)+
  new_scale("fill")+
  geom_tile(aes(fill=factor(EXpres)))+
  scale_fill_manual("Explosions",values=c("0"='transparent',"1"="red"))+
  scale_x_datetime(breaks=date_breaks("8 hour"),
                   date_labels="%H:%S",
                   timezone="US/Pacific")+
  xlab('Local Time (PST)')+
  scale_y_date(date_breaks="2 weeks",limits = c(min(DF$Date),max(DF$Date)))+
  theme_bw()+theme(legend.position="none")
dev.off()

##PNG instead of PDF
png(file=paste0('Diel_Porpoise_Explosions_AllSites_',Sys.Date(),'.png'),width=8,height=5,units="in",res=500)
ggplot(DF,aes(localDateTime,Date))+
  geom_tile(aes(fill=factor(Diel)))+scale_fill_manual(values=c("Day"="white","Night"="#9E9E9E50"))+
  new_scale("fill")+
  geom_tile(aes(fill=factor(PPpres)))+
  scale_fill_manual("Porpoise",values=c("0"='transparent',"1"="dodgerblue4"))+
  facet_grid(~Site)+
  new_scale("fill")+
  geom_tile(aes(fill=factor(EXpres)))+
  scale_fill_manual("Explosions",values=c("0"='transparent',"1"="red"))+
  scale_x_datetime(breaks=date_breaks("8 hour"),
                   date_labels="%H:%S",
                   timezone="US/Pacific")+
  xlab('Local Time (PST)')+
  scale_y_date(date_breaks="4 weeks")+
  theme_bw()+theme(legend.position="none")
dev.off()
