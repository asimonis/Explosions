
###########################
#Plot Mean Spectra of Explosions
#Anne Simonis
#13 April 2021

setwd('G:/Analysis/Explosion Parameters/2021-07-27')
EXFiles<-dir(pattern="Spec.rda")


for(f in 1:length(EXFiles)){
  load(EXFiles[f])
Dep<-substr(EXFiles[f],1,2)
AllSpec<-specMat
AllSpecNoise<-specMatNoise
AllSpecHF<-specMatHF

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

MeanSpec<-data.frame(freq,MeanSpec=SpecMean,Spec10=SpecPct[1,],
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
  scale_x_log10(breaks = breaks, minor_breaks = minor_breaks,limits=c(50,23000))+
  scale_y_continuous(limits=c(80,220))+
  ggtitle(paste('Mean Spectrum of all explosions \n Site ', Dep,sep=""))+
  labs(x = 'Frequency (Hz)',
       y = expression(paste('Spectrum Level (dB re 1uPa'^2,'/Hz)',sep="")),
       color = "") +
  theme_bw()+
  scale_color_manual(values = colors)


ggsave(paste(Dep,'MeanSpec.png',sep=""),plot=MeanSpecPlot,device="png",
       path='G:/Analysis/Plots/Seal Bombs/',width=5,height=5,units=c("in"),dpi=300)

}
beep()