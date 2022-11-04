#Calculate parameters for True and False explosion detections
#Combine all detections into a single dataframe
#Anne Simonis 28 December 2020


#Required Packages
library(PamBinaries)
library(seewave)
library(tuneR)
library(PAMpal)
library(PAMmisc)
library(dplyr)
library(lubridate)
library(beepr)
library(ggplot2)
library(signal)
source('~/GitHub/Explosions/R/bombCalcs.r')
source('~/GitHub/Explosions/R/bombSpec.r')
source('~/GitHub/Explosions/R/NoiseSpec.r')
source('~/GitHub/Explosions/R/kurtosis.r')
source('~/GitHub/Explosions/R/WeightedSpec.r')

#User-defined inputs
  #Soundtrap Calibration (based on serial number)
  #DP01,SB01,DP02,SB02,SC01 = 177
  #MA01,PP01 = 178

  Dep<-'SB02'
  cal = 177
  cal = 10^(cal/20)
  
  TrueDir = 'E:/Analysis/DetectorClips/SB02_ES_LoudExplosions/Detector Evaluation/True'
  FalseDir='E:/Analysis/DetectorClips/SB02_ES_LoudExplosions/Detector Evaluation/False'
  # TrueDir = 'C:/Users/anne.simonis.NMFS/Documents/Monterey Bay/Seal Bombs/DetectorClips/MA01_ES_LoudExplosions/Detector Evaluation/True'
  # FalseDir = 'C:/Users/anne.simonis.NMFS/Documents/Monterey Bay/Seal Bombs/DetectorClips/MA01_ES_LoudExplosions/Detector Evaluation/True'
  
  DepFileName<-paste(Dep,'_Explosions.rda',sep="")
  DepFileSpecName<-paste(Dep,'_Explosions_Spec.rda',sep="")
  ParamsDir<-paste('E:/Analysis/Explosion Parameters/',Sys.Date(),sep="")
  # ParamsDir<-paste('C:/Users/anne.simonis.NMFS/Documents/Monterey Bay/Seal Bombs/Explosion Parameters/',Sys.Date(),sep="")
  dir.create(ParamsDir)

#True Detections
wavFiles<-list.files(path=TrueDir,pattern='wav',full.names=TRUE,recursive=TRUE)

TrueDF<-lapply(wavFiles, function(x){
  clip<-readWave(x)
  bombParam<-bombCalcs(clip,winLen_sec=.1,bandpass_low_khz=.05,bandpass_high_khz=47,cal,PlotClip=FALSE)
  bombParam<-select(bombParam,-fmin_10dB, -fmax_10dB,-Q_10dB, -Q_3dB, -fmin_3dB, -fmax_3dB)
  bombParam$file<-basename(x)
  bombParam
})

TrueDF<-bind_rows(TrueDF)
TrueDF$Detector<-'Energy Sum'
TrueDF$Decision<-'True'
DetDF<-TrueDF

# specData<-lapply(wavFiles, function(x){
#   clip<-readWave(x)
#   EXSpec<-bombSpec(clip,winLen_sec=1,cal,bandpass_low_khz=.020,bandpass_high_khz=47)
# })
# 
# specNoise<-lapply(wavFiles, function(x){
#   clip<-readWave(x)
#   NoiseSpec<-NoiseSpec(clip,cal,winLen_sec=.1)
# })
# 
# specMat <- matrix(NA, nrow = nrow(specData[[1]]), ncol = length(specData))
# specMatHF <- matrix(NA, nrow = nrow(specData[[1]]), ncol = length(specData))
# specMatNoise<-matrix(NA, nrow = nrow(specData[[1]]), ncol = length(specData))
# 
# for (i in seq_along(specData)) {
#   specMat[,i] <- specData[[i]]$PSDdB
#   specMatHF[,i]<-specData[[i]]$PSDhf
#   specMatNoise[,i]<-specNoise[[i]]$PSDn
# }
# freq=specData[[1]]$freq

#False Detections
wavFiles<-list.files(path=FalseDir,pattern='wav',full.names=TRUE,recursive=TRUE)

FalseDF<-lapply(wavFiles, function(x){
  clip<-readWave(x)
  bombParam<-bombCalcs(clip,winLen_sec=.1,bandpass_low_khz=.05,bandpass_high_khz=47,cal,PlotClip=FALSE)
  bombParam<-select(bombParam,-fmin_10dB, -fmax_10dB,-Q_10dB, -Q_3dB, -fmin_3dB, -fmax_3dB)
  bombParam$file<-basename(x)
  bombParam
})

FalseDF<-bind_rows(FalseDF)
FalseDF$Detector<-'Energy Sum'
FalseDF$Decision<-'False'

#Combine into single dataframe
DetDF<-rbind(TrueDF,FalseDF)

#Add date/times to each detection
Dates<-lapply(DetDF$file,function(x){
  x<-substr(x,5,nchar(x)-4)
  DateExp<-gsub('_','.',x)
  Date=as_datetime(DateExp,format='%Y%m%d.%H%M%S')
  DateDF<-data.frame(Date=Date)
  DateDF$hms<-as.POSIXct(DateDF$Date,format="%Y-%m-%d",tz = "GMT")
  DateDF$Date<-as.Date(DateDF$hms)
  DateDF$Hour<-hour(DateDF$hms)
  DateDF$Time<-strftime(DateDF$hms,format="%H:%M:%S",tz = "GMT")
  DateDF
})

Dates<-bind_rows(Dates)
DetDF<-cbind(Dates,DetDF)

#Save parameters to central location
setwd(ParamsDir)
save(DetDF,file=DepFileName)
# save(list=c('freq','specMat','specMatHF','specMatNoise'),file=DepFileSpecName)
beep(sound=1)

#Eq 3 units: dB re 1 uPa2s
# SELcum<-10*log10(sum(10^(SELdB/10)))
#If "N" explosions are the same SELss, then SELcum = SELss + 10*log10(N)

# ###########################
# #Plot Mean Spectra of Explosions
# #Anne Simonis
# #13 April 2021
# 
# SpecMean <- 20 * log10(apply(specMat, 1, function(x) {
#   mean(10^(x/20),na.rm=TRUE)
# }))
# 
# SpecPct <- 20 * log10(apply(specMat, 1, function(x) {
#   quantile(10^(x/20),probs=c(.1,.9),na.rm=TRUE)
# }))
# 
# SpecMeanNoise <- 20 * log10(apply(specMatNoise, 1, function(x) {
#   mean(10^(x/20),na.rm=TRUE)
# }))
# 
# MeanSpec<-data.frame(Freq=specData[[1]]$Freq,MeanSpec=SpecMean,Spec10=SpecPct[1,],Spec90=SpecPct[2,],NoiseSpec=SpecMeanNoise)
# 
# minor_breaks <- rep(1:9, 21)*(10^rep(-10:10, each=9))
# breaks <- 10^(-10:10)
# # 
# pdf(paste(Dep,'MeanSpec.pdf',sep=""),5,5)
# ggplot(MeanSpec,aes(Freq,MeanSpec))+geom_line()+
#   geom_ribbon(aes(ymin=Spec10,ymax=Spec90),linetype=0,alpha=0.1)+
#   geom_line(aes(Freq,NoiseSpec),linetype="dashed")+
#   theme_bw()+xlab('Frequency (Hz)')+
#   scale_x_log10(breaks = breaks, minor_breaks = minor_breaks,limits=c(20,40000))+
#   ylab(expression(paste('Spectrum Level (dB re 1uPa'^2,'/Hz)',sep="")))
# dev.off()
# beep()
