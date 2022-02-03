library(sjPlot)
library(lubridate)
library(dplyr)


#Report true and false positive rate overall, and at each site. 
TrueDirDP01 = 'F:/Analysis/DetectorClips/DP01_ES_LoudExplosions/Detector Evaluation/True'
FalseDirDP01 = 'F:/Analysis/DetectorClips/DP01_ES_LoudExplosions/Detector Evaluation/False'

FalseDirDP02 = 'F:/Analysis/DetectorClips/DP02_ES_LoudExplosions/Detector Evaluation/False'

TrueDirSB01 = 'F:/Analysis/DetectorClips/SB01_ES_LoudExplosions/Detector Evaluation/True'
FalseDirSB01 = 'F:/Analysis/DetectorClips/SB01_ES_LoudExplosions/Detector Evaluation/False'

TrueDirSB02 = 'F:/Analysis/DetectorClips/SB02_ES_LoudExplosions/Detector Evaluation/True'
FalseDirSB02 = 'F:/Analysis/DetectorClips/SB02_ES_LoudExplosions/Detector Evaluation/False'

TrueDirSC01 = 'F:/Analysis/DetectorClips/SC01_ES_LoudExplosions/Detector Evaluation/True'
FalseDirSC01 = 'F:/Analysis/DetectorClips/SC01_ES_LoudExplosions/Detector Evaluation/False'

#Marina and Point Pinos are on other disk
TrueDirMA01 = 'C:/Users/anne.simonis.NMFS/Documents/Monterey Bay/Seal Bombs//DetectorClips/MA01_ES_LoudExplosions/Detector Evaluation/True'
FalseDirMA01 = 'C:/Users/anne.simonis.NMFS/Documents/Monterey Bay/Seal Bombs//DetectorClips/MA01_ES_LoudExplosions/Detector Evaluation/False'
TrueDirPP01 = 'C:/Users/anne.simonis.NMFS/Documents/Monterey Bay/Seal Bombs//DetectorClips/PP01_ES_LoudExplosions/Detector Evaluation/True'
FalseDirPP01 = 'C:/Users/anne.simonis.NMFS/Documents/Monterey Bay/Seal Bombs//DetectorClips/PP01_ES_LoudExplosions/Detector Evaluation/False'

#List files
DP01True<-list.files(path=TrueDirDP01,pattern='wav',full.names=TRUE,recursive=TRUE)
DP01False<-list.files(path=FalseDirDP01,pattern='wav',full.names=TRUE,recursive=TRUE)
DP02True<-list.files(path=TrueDirDP02,pattern='wav',full.names=TRUE,recursive=TRUE)
DP02False<-list.files(path=FalseDirDP02,pattern='wav',full.names=TRUE,recursive=TRUE)

SB01True<-list.files(path=TrueDirSB01,pattern='wav',full.names=TRUE,recursive=TRUE)
SB01False<-list.files(path=FalseDirSB01,pattern='wav',full.names=TRUE,recursive=TRUE)
SB02True<-list.files(path=TrueDirSB02,pattern='wav',full.names=TRUE,recursive=TRUE)
SB02False<-list.files(path=FalseDirSB02,pattern='wav',full.names=TRUE,recursive=TRUE)

SC01True<-list.files(path=TrueDirSC01,pattern='wav',full.names=TRUE,recursive=TRUE)
SC01False<-list.files(path=FalseDirSC01,pattern='wav',full.names=TRUE,recursive=TRUE)

MA01True<-list.files(path=TrueDirMA01,pattern='wav',full.names=TRUE,recursive=TRUE)
MA01False<-list.files(path=FalseDirMA01,pattern='wav',full.names=TRUE,recursive=TRUE)

PP01True<-list.files(path=TrueDirPP01,pattern='wav',full.names=TRUE,recursive=TRUE)
PP01False<-list.files(path=FalseDirPP01,pattern='wav',full.names=TRUE,recursive=TRUE)

True<-length(DP01True)+length(SB01True)+length(SB02True)+
  length(SC01True)+length(MA01True)+length(PP01True)
False<-length(DP01False)+length(DP02False)+length(SB01False)+length(SB02False)+
  length(SC01False)+length(MA01False)+length(PP01False)

paste('True Positives=',True,' of ',True+False, ' total (',round(100*True/(True+False)),'%)',sep="")
paste('False Positives=',False,' of ',True+False, ' total (',round(100*False/(True+False)),'%)',sep="")


Site<-c('DP','SB','SC','MA','PP','All')
TrueDet<-c(length(DP01True),(length(SB01True)+length(SB02True)),
           length(SC01True),length(MA01True),length(PP01True))
TotalDet<-c((length(DP01True)+length(DP01False)+length(DP02False)),
            (length(SB01True)+length(SB01False)+length(SB02True)+length(SB02False)),
            (length(SC01True)+length(SC01False)),(length(MA01True)+length(MA01False)),
            (length(PP01True)+length(PP01False)))

TrueDet[6]<-sum(TrueDet)
TotalDet[6]<-sum(TotalDet)
TrueDetRate = TrueDet/TotalDet

ColHeaders <-c('Site','Total Detections','True Detection Rate')
DetTable<-data.frame(Site,TotalDet,TrueDetRate)

setwd('C:/Users/anne.simonis.NMFS/Documents/Monterey Bay/Seal Bombs')
tab_df(DetTable,alternate.rows=T,
       title="Explosion Detections",
       col.header=ColHeaders,
       file = "ExplosionDetectionTable.doc")
