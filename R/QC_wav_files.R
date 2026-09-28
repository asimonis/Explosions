library(tuneR)
library(dplyr)
library(readr)
library(here)

# ============================================================
# USER SETTINGS
# ============================================================

# Deployment-specific acoustic level at digital full scale
# Change this for each deployment
#Site DP01,SB01,DP02,SB02,SC01 = 177
#MA01,PP01 = 178

full_scale_dB <- 178   
Dep<-'PP' 
  
# Flag events within this many dB of full scale
review_margin_dB <- 1

# Directory containing WAV files for this deployment
wav_dir <- here('data','Explosions',Dep)

# Explosion parameter table for this deployment
# Must include a filename column and PeakdB
load(here('data','Explosion Parameters_2026-09-23',paste0(Dep,"_Explosions.rda")))
params <- DetDF

# ============================================================
# 1. FLAG EVENTS BASED ON CALCULATED PEAK SPL
# ============================================================

params <- params %>%
  mutate(
    headroom_dB = full_scale_dB - PeakdB,
    peak_review_flag = PeakdB >= (full_scale_dB - review_margin_dB)
  )


# ============================================================
# 2. RAW WAV QC FUNCTION
# ============================================================

wav_qc <- function(wav_file) {
  
  wav <- readWave(wav_file)
  
  # Raw integer samples
  x <- wav@left
  
  # Digital full scale based on bit depth
  digital_full_scale <- 2^(wav@bit - 1)
  
  # How close waveform comes to digital full scale
  peak_fraction <- max(abs(x), na.rm = TRUE) / digital_full_scale
  
  # Largest sample-to-sample jump
  max_jump_fraction <-
    max(abs(diff(x)), na.rm = TRUE) / digital_full_scale
  
  tibble(
    file = basename(wav_file),
    bit_depth = wav@bit,
    sample_rate = wav@samp.rate,
    peak_fraction = peak_fraction,
    max_jump_fraction = max_jump_fraction,
    
    # Simple raw-waveform review flag
    raw_review_flag =
      peak_fraction >= 0.99 |
      max_jump_fraction >= 1.5
  )
}


# ============================================================
# 3. RUN RAW-WAV QC
# ============================================================

wav_files <- list.files(
  wav_dir,
  pattern = "\\.wav$",
  full.names = TRUE,
  recursive = TRUE
)

wav_qc_results <- bind_rows(
  lapply(wav_files, wav_qc)
)


# ============================================================
# 4. JOIN WAV QC TO EXPLOSION PARAMETERS
# ============================================================

# CHANGE "file" below if your parameter table uses a different
# filename column name.

qc <- params %>%
  left_join(
    wav_qc_results,
    by = "file"
  )


# ============================================================
# 5. CREATE FINAL REVIEW FLAG
# ============================================================

qc <- qc %>%
  mutate(
    
    # Review if:
    # 1. calculated PeakdB is within 1 dB of acoustic full scale
    # OR
    # 2. raw WAV approaches digital full scale / shows huge jump
    
    review_flag =
      peak_review_flag |
      raw_review_flag
  )


# ============================================================
# 6. REVIEW TABLE
# ============================================================

qc_flagged <- qc %>%
  dplyr::filter(review_flag) %>%
  arrange(desc(PeakdB)) %>%
  select(
    file,
    PeakdB,
    headroom_dB,
    peak_review_flag,
    peak_fraction,
    max_jump_fraction,
    raw_review_flag
  )

print(qc_flagged)


# ============================================================
# 7. SAVE RESULTS
# ============================================================

write.csv(
  qc,
  here('data','Explosion Parameters_2026-09-23',paste0(Dep,"_Explosion_QC.csv")),
  row.names = FALSE
)

write.csv(
  qc_flagged,
  here('data','Explosion Parameters_2026-09-23',paste0(Dep,"_Explosion_Clipping_QC.csv")),
  row.names = FALSE
)
