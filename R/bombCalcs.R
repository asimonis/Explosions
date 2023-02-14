#Function will compute parameters of explosion detections
#Inputs: 
#"wavFiles" is a list of wav filenames
#"winLen_sec" is the window length that clips will be reduced to (seconds)
#"bandpass_low/high are the freq limits of a bandpass filter (kHz)

#Duration is based on 5% and 95% levels of cumulative energy
#SEL is calculated on 100 ms window (integration time for mammalian hearing, and 
#also includes multiple bubble pulses from underwater explosions)
#Impulse Pressure is calculated based on duration
#Kurtosis is no longer calculated due to short duration wav clips
  
bombCalcs<-function(clip,winLen_sec=0.1,bandpass_low_khz=.050,bandpass_high_khz=47,cal,PlotClip=FALSE){

  sr<-as.numeric(clip@samp.rate)
  df <- data.frame(FS = sr) #set up data frame to save parameters
  WaveClip<-clip@left - mean(clip@left) #Account for DC offset
  Nbit <- clip@bit
  WavBit <- WaveClip/(2^(Nbit-1)) #Convert from counts to bits
  WaveCal<-WavBit*cal #Apply calibration value
  
  #Bandpass filter
  WaveFilt <- bwfilter(WaveCal, f = sr, n =4, from = bandpass_low_khz *1000, to=bandpass_high_khz*1000,
                       output = "Sample",bandpass = TRUE)
  
 #  #1. Extract explosion based on defined time period (winLen_sec), starting 3 ms before explosion peak
  PrePeak<-0.003*sr
  PostPeak<-(winLen_sec-0.003)*sr
  peakInd<-which.max(abs(WaveFilt))

  #Timeseries of user-defined Window length
  #If there's not enough time before peak, just use start of file
  if(peakInd-PrePeak+1<1){
    WaveSnippet<-WaveFilt[1:PostPeak]   
  }else{
    WaveSnippet<-WaveFilt[(peakInd-PrePeak+1):(peakInd+PostPeak)]
  }
  
  #Duration defined ISO 18405 Underwater Acoustic 95% energy 
  intE<-cumsum(WaveFilt[!is.na(WaveFilt)]^2)
  totalE<-tail(intE,n=1) 
  begin<-tail(which(intE<(.5*totalE - (.95*totalE/2))), n=1)
  finish<-tail(which(intE<(.5*totalE + (.95*totalE/2))), n=1)
  dur<-(finish - begin)/sr 
  df$Dur95 <- dur
  
  #Timeseries of 95% energy 
  WaveDur95<-WaveFilt[begin:finish]
  
  #Calculate Sound Pressure Levels at Zero-to-Peak,Peak-to-Peak 3dB, 10dB, and 95% energy
  peak<-max(abs(WaveFilt))
  peakHigh<-max(WaveFilt)
  peakLow<-min(WaveFilt)
  PP<-peakHigh+abs(peakLow)
  PPdB<-10*log10(PP^2)
  PeakdB<-10*log10(peak^2)
  dbWave<-10*log10(WaveFilt^2)
  
  ##Not currently reporting RMS values
  # RMS3dBStart<-tail(which(dbWave[1:which.max(dbWave)]<(max(dbWave)-3)),n=1)
  # RMS3dBStop<-head(which(dbWave[which.max(dbWave):length(dbWave)]<(max(dbWave)-3)),n=1)+which.max(dbWave)
  # RMS10dBStart<-tail(which(dbWave[1:which.max(dbWave)]<(max(dbWave)-10)),n=1)
  # RMS10dBStop<-head(which(dbWave[which.max(dbWave):length(dbWave)]<(max(dbWave)-10)),n=1)+which.max(dbWave)
  # if(identical(RMS3dBStart,integer(0))){RMS3dBStart<-1}
  # if(identical(RMS10dBStart,integer(0))){RMS10dBStart<-1}
  # if(identical(RMS3dBStop,integer(0))){RMS3dBStop<-length(dbWave)}
  # if(identical(RMS10dBStop,integer(0))){RMS10dBStop<-length(dbWave)}
  # 
  # DurRMS10<-(RMS10dBStop-RMS10dBStart)/sr
  # DurRMS3<-(RMS3dBStop-RMS3dBStart)/sr
  # 
  # RMS10dB<-20*log10(sqrt(sum(WaveFilt[RMS10dBStart:RMS10dBStop]^2)/(DurRMS10)))
  # RMS3dB<-20*log10(sqrt(sum(WaveFilt[RMS3dBStart:RMS3dBStop]^2)/(DurRMS3)))
  # RMS95<-20*log10(sqrt(sum(WaveFilt[begin:finish]^2)/(finish-begin)))
  
  ###################################################################################
  #Sound Exposure Level, Impulse Pressure
  ImpdB<-10*log10(sum(abs(WaveDur95))/sr)
  
  #Kurtosis needs to be calculated over a minimum 30 s window so we don't calculate it for short explosion snippets
  #SeeHamernik, R. P., Qiu, W., and Davis, B. (2003).
  # " The effects of the amplitude distribution of equal energy exposures on
  # noise-induced hearing loss: The kurtosis metric," 
  # J. Acoust. Soc. Am. 114, 386-395. https://doi.org/10.1121/1.1582446
  # Kurt<-kurtosis(WaveFilt)
  
  df<-cbind(df,PeakdB,PPdB,ImpdB)
  
  #Time-based SEL (unweighted)
  SELtime<-10*log10(sum(WaveSnippet^2)/sr)
  df<-cbind(df,SELtime)
  
  #Report spectral features with Window
  #2. Apply Hann window 
  win <- hanning(length(WaveFilt))
  WaveWin <- win *  WaveFilt 
  
  #3. Zero-pad
  Nfft0<-as.numeric(nextn(length(WaveWin),2))
  if(Nfft0>length(WaveWin)){
  WaveWin[(length(WaveWin)+1):Nfft0]<-0}

  #4. Calculate spectral features on windowed time series
  SpecWin<-10*log10((Mod(fft(WaveWin))^2)/mean(win^2))
  SpecWin[!is.finite(SpecWin)] <- NA
  SpecWin<-SpecWin[1:(length(SpecWin)/2)]
  
  res<-sr/length(WaveWin)
  freq<-seq(from=res, to=sr/2,by=res)
  SignalSpec <- cbind(freq, SpecWin)
  
  # # Finding 10/3 dB bandwidth - modified 'Q' function from seewave package
  dbBW10 <- data.frame(PAMpal:::Qfast(SignalSpec, f=sr, level=-10, plot=FALSE))
  colnames(dbBW10) <- c('Q_10dB', 'fmin_10dB', 'fmax_10dB', 'BW_10dB')
  dbBW10$centerHz_10dB <- dbBW10$fmax_10dB - (dbBW10$BW_10dB/2)
  df <- cbind(df, dbBW10)

  dbBW3 <- data.frame(PAMpal:::Qfast(SignalSpec, f=sr, level=-3, plot=FALSE))
  colnames(dbBW3) <- c('Q_3dB', 'fmin_3dB', 'fmax_3dB', 'BW_3dB')
  dbBW3$centerHz_3dB <- dbBW3$fmax_3dB - (dbBW3$BW_3dB/2)
  df <- cbind(df, dbBW3)
  
  #Peak Frequency
  PeakInd<-which.max(SpecWin)
  PeakFreq<-freq[PeakInd]
  df<-cbind(df,PeakFreq)

  #Plot the clip and show start/end of 95% energy and optional RMS 3dB and 10dB values 
  if (PlotClip==TRUE){
    spectro(WaveCal,sr,wl=2000,wn="hanning",flim=c(0,5),collevels=seq(-50,0,1),scale=FALSE)
    plot(WaveCal,pch='.')
    points(begin,mean(WaveCal),pch=8,col='red')
    points(finish,mean(WaveCal),pch=8,col='red')
    abline(v=begin,col="red")
    abline(v=finish,col="red")
    # abline(v=RMS10dBStart,col="cyan")
    # abline(v=RMS10dBStop,col="cyan")
    # abline(v=RMS3dBStart,col="green")
    # abline(v=RMS3dBStop,col="green")
    readline(prompt="Press [enter] to continue")}
  
  ##Sound Exposure Levels
  #Weighted SEL calculations (without window)
  Nfft<-as.numeric(length(WaveSnippet))
  res<-sr/Nfft
  f<-seq(from=res, to=sr/2,by=res)/1000
  
  Spec<-fft(WaveSnippet)
  PSD<-2*(abs(Spec[1:(Nfft/2)])^2) #half of FFT
  PSDdB<-10*log10(PSD) 
  
  #Frequency-based SEL (unweighted)
  SELfreq<-10*log10(sum(10^(PSDdB/10))/(Nfft*sr))
  ##Don't convert to dB (Verify that this is the same as SELfreq)
  SELfreqClearer<-10*log10(sum(PSD)/(Nfft*sr))
  df<-cbind(df,SELfreq)
  
  #Apply weights to PSD
  PSDw<-WeightedSpec(f,PSD)
  
  #Weighted Frequency-based SEL
  SELwLF<-10*log10(sum(10^(PSDw$PSDlf/10))/(Nfft*sr))#Convert to linear to integrate, then convert to dB
  SELwMF<-10*log10(sum(10^(PSDw$PSDmf/10))/(Nfft*sr))#Convert to linear to integrate, then convert to dB
  SELwHF<-10*log10(sum(10^(PSDw$PSDhf/10))/(Nfft*sr))#Convert to linear to integrate, then convert to dB
  df<-cbind(df,SELwLF,SELwMF,SELwHF)

  return(df) }



