#Required packages
library(mgcv)
library(lunar)
library(lubridate)
library(ggplot2)
library(ggnewscale)
library(chron)
library(scales)

DFDir<-'G:/Analysis/Full Dataframes'
savedir<-'G:/Analysis/Plots/Porpoise and Explosions'
ModelScale<-'10min'
#Combine site data into a single dataframe
DF<-data.frame()
files<-dir(path=DFDir,pattern=ModelScale)
setwd(DFDir)
for(f in 1:length(files)){
  load(files[f])
  if(files[f]=="DP_10min.rda"){DF10<-DF10[!duplicated(DF10$interval),]}
  DF<-rbind(DF,DF10)
  remove(DF10)
}

DF$local<-with_tz(DF$interval,tzone="US/Pacific")
DF$Hour<-hour(DF$local)
DF$localtime<-strftime(DF$local,format="%H:%M")
DF$localDateTime<-as.POSIXct(DF$localtime,format="%H:%M") #Trick for plotting
DF$Date<-as.Date(DF$local)

setwd(savedir)
pdf('Diel_Porpoise_Explosions_AllSites.pdf',8,5)
ggplot(DF,aes(localDateTime,Date))+
  geom_tile(aes(fill=Diel))+scale_fill_manual(values=c("Day"="white","Night"="#9E9E9E50"))+
  new_scale("fill")+
  geom_tile(aes(fill=factor(PPpres)),alpha=0.8)+
  scale_fill_manual("Porpoise",values=c("0"=NA,"1"="dodgerblue4"))+
  facet_grid(~Site)+
  new_scale("fill")+
  geom_tile(aes(fill=factor(EXpres)),alpha=0.8)+
  scale_fill_manual("Explosions",values=c("0"=NA,"1"="red"))+
  scale_x_datetime(breaks=date_breaks("8 hour"),
                   date_labels="%H:%S",
                   timezone="US/Pacific")+
  xlab('Local Time (PST)')+
  scale_y_date(date_breaks="4 weeks")+
  theme_bw()+theme(legend.position="none")
dev.off()

##PNG instead of PDF
png('Diel_Porpoise_Explosions_AllSites.png',width=8,height=5,units="in",res=500)
ggplot(DF,aes(localDateTime,Date))+
       geom_tile(aes(fill=Diel))+scale_fill_manual(values=c("Day"="white","Night"="#9E9E9E50"))+
   new_scale("fill")+
   geom_tile(aes(fill=factor(PPpres)),alpha=0.8)+
   scale_fill_manual("Porpoise",values=c("0"=NA,"1"="dodgerblue4"))+
   facet_grid(~Site)+
   new_scale("fill")+
   geom_tile(aes(fill=factor(EXpres)),alpha=0.8)+
   scale_fill_manual("Explosions",values=c("0"=NA,"1"="red"))+
   scale_x_datetime(breaks=date_breaks("8 hour"),
                                           date_labels="%H:%S",
                                           timezone="US/Pacific")+
   xlab('Local Time (PST)')+
   scale_y_date(date_breaks="4 weeks")+
   theme_bw()+theme(legend.position="none")
dev.off()
