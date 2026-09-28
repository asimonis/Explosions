
###########################
#Plot Mean Spectra of Explosions
#Anne Simonis
#13 April 2021 updated 9/27/2026

library(ggplot2)
library(beepr)
library(dplyr)
library(here)

setwd(here('data','Explosion Parameters_2026-09-23'))
EXFiles<-dir(pattern="Spec.rda")

for(f in 1:length(EXFiles)){
  load(EXFiles[f])
  Dep<-substr(EXFiles[f],1,2)
  
  freq<-freq*1000
  #For sites sampled at 96 kHz
  #Reduce spectra to 0-24 kHz
  if(Dep %in% c('DP','SC','SB')){
    keep<-which(freq<=24000)
    freq<-freq[keep]
    specMat<-specMat[keep,]
    specMatHF<-specMatHF[keep,]
    specMatNoise<-specMatNoise[keep,]
  }
  
#PP and MA were sampled at 48 kHz
#Need to interpolate spectra
#Create vector of frequncies 
specMati<-matrix(nrow=32768,ncol=ncol(specMat))
specMatHFi<-matrix(nrow=32768,ncol=ncol(specMatHF))
specMatNoisei<-matrix(nrow=32768,ncol=ncol(specMatNoise))
res<-0.7324219
freqi<-seq(res,24000,length.out=32768)

for(i in 1:ncol(specMat)){
fSpec<-approxfun(freq,specMat[,i]) #Interpolation function for latitudes
fSpecHF<-approxfun(freq,specMatHF[,i]) #
fSpecNoise<-approxfun(freq,specMatNoise[,i]) 
specMati[,i]<-fSpec(freqi)
specMatHFi[,i]<-fSpecHF(freqi)
specMatNoisei[,i]<-fSpecNoise(freqi)
}

if(f==1){
AllSpec<-specMati
AllSpecHF<-specMatHFi
AllSpecNoise<-specMatNoisei
}else{
  AllSpec<-cbind(AllSpec,specMati)
  AllSpecHF<-cbind(AllSpecHF,specMatHFi)
  AllSpecNoise<-cbind(AllSpecNoise,specMatNoisei)
}
}
  
SpecMean <- 10 * log10(apply(AllSpec, 1, function(x) {
  mean(10^(x/10),na.rm=TRUE)
}))

SpecPct <- 10 * log10(apply(AllSpec, 1, function(x) {
  quantile(10^(x/10),probs=c(.1,.9),na.rm=TRUE)
}))

SpecMeanHF <- 10 * log10(apply(AllSpecHF, 1, function(x) {
  mean(10^(x/10),na.rm=TRUE)
}))

SpecPctHF <- 10 * log10(apply(AllSpecHF, 1, function(x) {
  quantile(10^(x/10),probs=c(.1,.9),na.rm=TRUE)
}))

SpecMeanNoise <- 10 * log10(apply(AllSpecNoise, 1, function(x) {
  mean(10^(x/10),na.rm=TRUE)
}))

MeanSpec<-data.frame(freq=freqi,MeanSpec=SpecMean,Spec10=SpecPct[1,],
                     Spec90=SpecPct[2,],NoiseSpec=SpecMeanNoise,
                     MeanSpecHF=SpecMeanHF,Spec10HF=SpecPctHF[1,],Spec90HF=SpecPctHF[2,])

minor_breaks <- rep(1:9, 5)*(10^rep(-0:4, each=9))
breaks <- 10^(0:4)

colors <- c("Explosion" = "black", "VHF-weighted" = "blue","Noise" = "black")

MeanSpec$freq<-MeanSpec$freq
MeanSpecPlot<-ggplot(MeanSpec,aes(freq,MeanSpec,color="Explosion"))+geom_line()+
  geom_ribbon(aes(ymin=Spec10,ymax=Spec90),linetype=0,alpha=0.1)+
  geom_line(aes(freq,NoiseSpec,color="Noise"),linetype="dashed")+
  geom_line(aes(freq,MeanSpecHF,color="VHF-weighted"))+
  geom_ribbon(aes(ymin=Spec10HF,ymax=Spec90HF),linetype=0,alpha=0.1,fill="blue")+
  scale_x_log10(breaks = breaks, minor_breaks = minor_breaks,limits=c(50,23000))+
  scale_y_continuous(limits=c(0,150))+
  labs(x = 'Frequency (Hz)',
       y = expression(paste('Spectrum Level (dB re 1uPa'^2,'/Hz)',sep="")),
       color = "") +
  theme_bw()+
  scale_color_manual(values = colors)


ggsave('MeanSpec_wHFweighting_2026Sep27.png',plot=MeanSpecPlot,device="png",
       path=here('plots','explosion spectra'),width=6,height=5,units=c("in"),dpi=300)

beep()
