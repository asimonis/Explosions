#Picked one SB explosion that is not clipped (SB0120190807_052701_897.wav)
#Calculate the parameters with the original and the corrected code
#Compare to assess differences

source("C:/Users/annes/Documents/Github/Explosions/R/bombCalcs_corrected_spectra.R")
source("C:/Users/annes/Documents/Github/Explosions/R/bombCalcs_original.R")


#Identify 1 SB explosion that is not clipped
SBex<-readWave(here('data','example explosions','SB0120190807_052701_897.wav'))
x <- SBex@left
full_scale <- 2^(SBex@bit - 1)

#Peak should be well below full scale
peak_fraction <- max(abs(x)) / full_scale
peak_fraction

#Don't want repeating extreme values
sum(abs(x) >= 0.99 * full_scale)
sum(abs(x) >= 0.995 * full_scale)

#Check for wraparound
dx <- diff(x)

max(abs(dx))
which(abs(dx) > full_scale)

#Calculate parameters with original code 
DetDF<-lapply(wavFiles, function(x){
  clip<-readWave(x)
  bombParam<-bombCalcs(clip,winLen_sec=.1,bandpass_low_khz=.05,bandpass_high_khz=47,cal,PlotClip=FALSE)
  bombParam<-select(bombParam,-fmin_10dB, -fmax_10dB,-Q_10dB, -Q_3dB, -fmin_3dB, -fmax_3dB)
  bombParam$file<-basename(x)
  bombParam
})

#Calculate parameters with updated code 
DetDF_fixed<-lapply(wavFiles, function(x){
  clip<-readWave(x)
  bombParam<-bombCalcs_corrected_spectra(clip,winLen_sec=.1,bandpass_low_khz=.05,bandpass_high_khz=47,cal,PlotClip=FALSE)
  bombParam<-select(bombParam,-fmin_10dB, -fmax_10dB,-Q_10dB, -Q_3dB, -fmin_3dB, -fmax_3dB)
  bombParam$file<-basename(x)
  bombParam
})


#calculate SpecWin with old and updated code
n <- min(
  length(SpecWin),
  length(SpecWin_corrected)
)

delta <- SpecWin_corrected[1:n] -  SpecWin[1:n]

summary(delta)
sd(delta, na.rm = TRUE)
#Exclude Nyquist point
delta_interior <- delta[2:(length(delta)-1)]

summary(delta_interior)
sd(delta_interior, na.rm = TRUE)



