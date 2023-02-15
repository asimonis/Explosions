#Analytical methods used in Simonis et al 2023 "Reduced harbor porpoise (Phocoena 
#phocoena) activity following seal bomb explosions in Monterey Bay, California"

#Methods to calculate common noise metrics relevant to marine mammal noise exposure, 
#including audiogram weighted spectra for different marine mammal hearing groups
#Follows guidance of ISO 18405 Underwater Acoustic Terminology   
#data subfolder contains 20 wav files of explosions (1-second each) from Monterey Bay (Site SB) from August 2019 

#Confirm Here Package knows where to look for code & data
here::i_am('R/Process_Explosions.R')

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
library(here)

#Define path to functions that we will use
source(here('R', 'bombCalcs.r'))
source(here('R', 'bombSpec.r'))
source(here('R', 'NoiseSpec.r'))
source(here('R', 'WeightedSpec.r'))

#User-defined inputs
#Soundtrap Calibration based on serial number of instrument + hydrophone: http://oceaninstruments.azurewebsites.net/App/#/%23 
#Site DP01,SB01,DP02,SB02,SC01 = 177
#MA01,PP01 = 178

Dep<-'SB01' #Deployment Name
cal<-177   #Calibration value (dB) 
cal<-10^(cal/20) #convert to linear value
EXDir<-here('data','example explosions') #Folder where explosion wav files are saved

DepFileName<-paste(Dep,'_Explosions.rda',sep="")
DepFileSpecName<-paste(Dep,'_Explosions_Spec.rda',sep="")
ParamsDir<-here('data',paste0('Explosion Parameters_',Sys.Date()))
dir.create(ParamsDir)

#List All Explosion Detections (1-sec wav file output by Pamguard)
wavFiles<-list.files(path=EXDir,pattern='wav',full.names=TRUE,recursive=TRUE)

#Calculate suite of features for each explosion
DetDF<-lapply(wavFiles, function(x){
  clip<-readWave(x)
  bombParam<-bombCalcs(clip,winLen_sec=.1,bandpass_low_khz=.05,bandpass_high_khz=47,cal,PlotClip=FALSE)
  bombParam<-select(bombParam,-fmin_10dB, -fmax_10dB,-Q_10dB, -Q_3dB, -fmin_3dB, -fmax_3dB)
  bombParam$file<-basename(x)
  bombParam
})

DetDF<-bind_rows(DetDF)
DetDF$Detector<-'Energy Sum' #Name of Pamguard detector (can remove this if it's not useful)

#Calculate Explosion Spectra, bandpass filter 20-47000 Hz
specData<-lapply(wavFiles, function(x){
  clip<-readWave(x)
  EXSpec<-bombSpec(clip,winLen_sec=1,cal,bandpass_low_khz=.020,bandpass_high_khz=47)
})

specNoise<-lapply(wavFiles, function(x){
  clip<-readWave(x)
  NoiseSpec<-NoiseSpec(clip,cal,winLen_sec=.1)
})

specMat <- matrix(NA, nrow = nrow(specData[[1]]), ncol = length(specData))
specMatHF <- matrix(NA, nrow = nrow(specData[[1]]), ncol = length(specData))
specMatNoise<-matrix(NA, nrow = nrow(specData[[1]]), ncol = length(specData))

for (i in seq_along(specData)) {
  specMat[,i] <- specData[[i]]$PSDdB
  specMatHF[,i]<-specData[[i]]$PSDhf
  specMatNoise[,i]<-specNoise[[i]]$PSDn
}
freq=specData[[1]]$freq

#Add date/times to each detection from wav filename 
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
save(list=c('freq','specMat','specMatHF','specMatNoise'),file=DepFileSpecName)
beep(sound=1)

#Cumulative SEL (not currently included, but leaving in as a reference)
#Eq 3 units: dB re 1 uPa2s
# SELcum<-10*log10(sum(10^(SELdB/10)))
#If "N" explosions are the same SELss, then SELcum = SELss + 10*log10(N)


