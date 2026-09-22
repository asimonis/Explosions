#Create dataframe of explosion spectra
#Calculate and plot median, 5%, 95% of spectra

#Inputs: 
#"wavFiles" is a vector of wav filenames
#"winLen_sec" is the window length that clips will be reduced to (seconds)
#"bandpass_low/high are the freq limits of a bandpass filter (kHz)


bombSpec<-function(clip,winLen_sec=1,cal,bandpass_low_khz=.020,bandpass_high_khz=48){
  
  sr<-as.numeric(clip@samp.rate)
  thisDf <- data.frame(FS = sr)
  WaveClip<-clip@left - mean(clip@left) #Account for DC offset
  sr<-clip@samp.rate
  Nbit <- clip@bit
  WavBit <- WaveClip/(2^(Nbit-1))
  WaveCal<-WavBit*cal
  

  #1. Bandpass filter
  WaveFilt <- bwfilter(WaveCal, f = sr, n =4, from = bandpass_low_khz *1000, to=bandpass_high_khz*1000,
                       output = "Sample",bandpass = TRUE)
  
  #Center explosion 
  Centering<-.5*winLen_sec*sr
  peakInd<-which.max(abs(WaveFilt))
  CenterBlock<-Centering-peakInd
  if(peakInd>Centering){
    WaveFiltc<-WaveFilt[abs(CenterBlock):length(WaveFilt)]
    WaveFiltc[(length(WaveFiltc)+1):(length(WaveFilt)-CenterBlock)]<-0
  }else{
    WaveFiltc<-rep(0,CenterBlock)
    WaveFiltc[(CenterBlock+1):length(WaveFilt)]<-WaveFilt[1:(length(WaveFilt)-CenterBlock)]
  }

  #2. Apply Hann window 
  win <- hanning(length(WaveFiltc))
  WaveWin <- win *  WaveFiltc 
  
  #3. Zero-pad
  Nfft <- as.numeric(nextn(length(WaveWin), 2))
  WavePad <- c(
    WaveWin,
    rep(0, Nfft - length(WaveWin)))
  
  #4. Calculate PSD
  X <- fft(WavePad)
  #Two-sided PSD
  PSD <- Mod(X)^2 / (sr * sum(win^2))
 
  # Keep positive frequencies through Nyquist; exclude DC
  idx <- 2:(Nfft/2 + 1)
  PSD <- PSD[idx]

  # Frequency vector, kHz
  freq <- (1:(Nfft/2)) * sr/Nfft / 1000  # kHz
  
  # Convert to one-sided PSD.
  # Double positive frequencies except Nyquist.
  PSD[1:(length(PSD)-1)] <-
    2 * PSD[1:(length(PSD)-1)]
  
  #Apply weights to PSD
  PSDw<-WeightedSpec(freq,PSD)
 
  SignalSpec <- data.frame(freq=freq, PSDw)
  
  return(SignalSpec) }






