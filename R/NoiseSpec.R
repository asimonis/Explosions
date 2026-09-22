#Create datafrmae of noise spectra from explosion detections
#Calculate and plot median, 5%, 95% of spectra

#Inputs: 
#"wavFiles" is a vector of wav filenames
#"winLen_sec" is the window length that clips will be reduced to (seconds)
#"bandpass_low/high are the freq limits of a bandpass filter (kHz)


NoiseSpec<-function(clip,winLen_sec=.1,cal){
  
  sr<-as.numeric(clip@samp.rate)
  thisDf <- data.frame(FS = sr)
  WaveClip<-clip@left - mean(clip@left) #Account for DC offset
  sr<-clip@samp.rate
  Nbit <- clip@bit
  WavBit <- WaveClip/(2^(Nbit-1))
  WaveCal<-WavBit*cal
  
  #Noise snippet (100 ms)
  WaveNoise<-WaveCal[1:((winLen_sec)*sr)]
  
  #2. Apply Hann window 
  win <- hanning(length(WaveNoise))
  WaveWinNoise <- win *  WaveNoise 
  
  #3. Zero-pad to Nfft0
  Nfft0 <- as.numeric(nextn(length(WaveCal), 2))
  WavePadNoise <- c(
    WaveWinNoise,
    rep(0, Nfft - length(WaveWinNoise))
  )
  
  #4. FFT
  X <- fft(WavePadNoise)
  
  #5. Two-sided PSD
  PSDnoise <- Mod(X)^2 / (sr * sum(win^2))
  
  #Keep positive frequencies through Nyquist; exclude DC
  idx <- 2:(Nfft/2 + 1)
  
  PSDnoise <- PSDnoise[idx]
  freqN <- (1:(Nfft/2)) * sr/Nfft / 1000
  
  #Convert to one-sided PSD
  # Double positive-frequency bins except Nyquist
  PSDnoise[1:(length(PSDnoise)-1)] <-
    2 * PSDnoise[1:(length(PSDnoise)-1)]
  
  #Convert to dB re 1 uPa^2/Hz
  NoiseSpecWindB <- 10 * log10(PSDnoise)
  
  NoiseSpec <- data.frame(
    freq = freqN,
    PSDn = NoiseSpecWindB)
  
  return(NoiseSpec) }






