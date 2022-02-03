#Create datafrmae of noise spectra from explosion detections
#Calculate and plot median, 5%, 95% of spectra

#Inputs: 
#"wavFiles" is a vector of wav filenames
#"winLen_sec" is the window length that clips will be reduced to (seconds)
#"bandpass_low/high are the freq limits of a bandpass filter (kHz)


NoiseSpec<-function(clip,winLen_sec=.1,cal,Nfft0){
  
  sr<-as.numeric(clip@samp.rate)
  thisDf <- data.frame(FS = sr)
  WaveClip<-clip@left - mean(clip@left) #Account for DC offset
  sr<-clip@samp.rate
  Nbit <- clip@bit
  WavBit <- WaveClip/(2^(Nbit-1))
  WaveCal<-WavBit*cal
  
  #3. Zero-pad
  Nfft0<-as.numeric(nextn(length(WaveCal),2)) #use same FFT as full clips
  
  #Noise snippet (100 ms)
  WaveNoise<-WaveCal[1:((winLen_sec)*sr)]
  
  #2. Apply Hann window 
  win <- hanning(length(WaveNoise))
  WaveWinNoise <- win *  WaveNoise 
  
  #3. Zero-pad
  if(Nfft0>length(WaveWinNoise)){
    WaveWinNoise[(length(WaveWinNoise)+1):Nfft0]<-0}
  
  #4. Calculate PSD
  NoiseSpecFull<- Mod(fft(WaveWinNoise))^2
  NoiseSpecWin<-NoiseSpecFull[1:(length(NoiseSpecFull)/2)]*2 #only keep real half of spectrum, but double the energy
  NoiseSpecWindB<-10*log10(NoiseSpecWin)
  
  resN<-sr/Nfft0
  freqN<-seq(from=resN, to=sr/2,by=resN)/1000
  
  NoiseSpec <-data.frame(freq=freqN,PSDn=NoiseSpecWindB)
  
  return(NoiseSpec) }






