
###########################
#Plot Mean Spectra of Explosions (96 kHz sample rate only)
#Anne Simonis
#16 December 2021

library(ggplot2)
library(beepr)
library(dplyr)

setwd('F:/Analysis/Explosion Parameters/2022-01-27')
EXFiles<-dir(pattern="Spec.rda")

for(f in 1:length(EXFiles)){
  #Skip sites 'PP' and 'MA' with lower sampling rates
  Dep<-substr(EXFiles[f],1,2)
  if(Dep %in% c('MA','PP')){
    next
  }
  load(EXFiles[f])
  freq<-freq*1000
  
if(f==1){
    AllSpec<-specMat
    AllSpecHF<-specMatHF
    AllSpecNoise<-specMatNoise
  }else{
    AllSpec<-cbind(AllSpec,specMat)
    AllSpecHF<-cbind(AllSpecHF,specMatHF)
    AllSpecNoise<-cbind(AllSpecNoise,specMatNoise)
  }
}

SpecMean <- 20 * log10(apply(AllSpec, 1, function(x) {
  mean(10^(x/20),na.rm=TRUE)
}))

SpecPct <- 20 * log10(apply(AllSpec, 1, function(x) {
  quantile(10^(x/20),probs=c(.1,.9),na.rm=TRUE)
}))

SpecMeanHF <- 20 * log10(apply(AllSpecHF, 1, function(x) {
  mean(10^(x/20),na.rm=TRUE)
}))

SpecPctHF <- 20 * log10(apply(AllSpecHF, 1, function(x) {
  quantile(10^(x/20),probs=c(.1,.9),na.rm=TRUE)
}))

SpecMeanNoise <- 20 * log10(apply(AllSpecNoise, 1, function(x) {
  mean(10^(x/20),na.rm=TRUE)
}))

MeanSpec<-data.frame(freq=freq,MeanSpec=SpecMean,Spec10=SpecPct[1,],
                     Spec90=SpecPct[2,],NoiseSpec=SpecMeanNoise,
                     MeanSpecHF=SpecMeanHF,Spec10HF=SpecPctHF[1,],Spec90HF=SpecPctHF[2,])

minor_breaks <- rep(1:9, 5)*(10^rep(-0:4, each=9))
breaks <- 10^(0:4)

colors <- c("Unweighted" = "black", "HF-weighted" = "blue")

MeanSpec$freq<-MeanSpec$freq
MeanSpecPlot<-ggplot(MeanSpec,aes(freq,MeanSpec))+geom_line()+
  geom_ribbon(aes(ymin=Spec10,ymax=Spec90),linetype=0,alpha=0.1)+
  geom_line(aes(freq,NoiseSpec,color="Unweighted"),linetype="dashed")+
  geom_line(aes(freq,MeanSpecHF,color="HF-weighted"))+
  geom_ribbon(aes(ymin=Spec10HF,ymax=Spec90HF),linetype=0,alpha=0.1,fill="blue")+
  scale_x_log10(breaks = breaks, minor_breaks = minor_breaks,limits=c(50,47000))+
  scale_y_continuous(limits=c(80,225))+
  labs(x = 'Frequency (Hz)',
       y = expression(paste('Spectrum Level (dB re 1uPa'^2,'/Hz)',sep="")),
       color = "") +
  theme_bw()+
  scale_color_manual(values = colors)


ggsave('MeanSpec_wHFweighting_96kHz_2022Jan27.png',plot=MeanSpecPlot,device="png",
       path='F:/Analysis/Plots/Seal Bombs/',width=6,height=5,units=c("in"),dpi=300)

beep()
