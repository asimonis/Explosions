library(tuneR)
library(dplyr)
library(here)

# ============================================================
# USER SETTINGS
# ============================================================

base_dir <- here('data','Explosions') 

# Read the table of flagged events
qc_flagged <- read.csv(
  here('data','Explosion Parameters',"Explosion_Clipping_QC.csv"),
  stringsAsFactors = FALSE
)

# If your filename column has a different name, change this:
filename_col <- "file"

# ============================================================
# FUNCTION TO FIND WAV PATH
# ============================================================

get_wav_path <- function(filename, base_dir) {
  
  # Deployment prefix: DP, SB, SC
  deployment <- substr(filename, 1, 2)
  
  wav_path <- file.path(
    base_dir,
    deployment,
    filename
  )
  
  wav_path
}


# ============================================================
# FUNCTION TO PLOT RAW WAVEFORM AROUND PEAK
# ============================================================

plot_wav_review <- function(wav_file,
                            window_ms = 20) {
  
  wav <- readWave(wav_file)
  
  x <- wav@left
  sr <- wav@samp.rate
  
  full_scale <- 2^(wav@bit - 1)
  
  # Raw peak
  peak_i <- which.max(abs(x))
  
  # Number of samples on either side
  half_window <- round(
    (window_ms / 1000) * sr / 2
  )
  
  start_i <- max(1, peak_i - half_window)
  end_i   <- min(length(x), peak_i + half_window)
  
  idx <- start_i:end_i
  
  # Time relative to raw peak, in ms
  t_ms <- (idx - peak_i) / sr * 1000
  
  plot(
    t_ms,
    x[idx],
    type = "l",
    xlab = "Time relative to peak (ms)",
    ylab = "Raw sample value",
    main = basename(wav_file)
  )
  
  # Digital limits
  abline(
    h = c(
      -full_scale,
      full_scale - 1
    ),
    lty = 2
  )
  
  # Add points so individual samples are visible
  points(
    t_ms,
    x[idx],
    pch = 16,
    cex = 0.4
  )
}


# ============================================================
# CREATE REVIEW COLUMNS
# ============================================================

if (!"overload_label" %in% names(qc_flagged)) {
  qc_flagged$overload_label <- NA_character_
}

if (!"review_notes" %in% names(qc_flagged)) {
  qc_flagged$review_notes <- NA_character_
}


# ============================================================
# INTERACTIVE REVIEW LOOP
# ============================================================

for (i in seq_len(nrow(qc_flagged))) {
  
  filename <- qc_flagged[[filename_col]][i]
  
  wav_file <- get_wav_path(
    filename,
    base_dir
  )
  
  cat("\n====================================\n")
  cat("File:", filename, "\n")
  cat("Record", i, "of", nrow(qc_flagged), "\n")
  
  if (!file.exists(wav_file)) {
    
    cat("WAV NOT FOUND:\n", wav_file, "\n")
    
    qc_flagged$overload_label[i] <- "wav unavailable"
    
    next
  }
  
  # Plot waveform
  plot_wav_review(
    wav_file,
    window_ms = 20
  )
  
  # Print useful QC values
  if ("PeakdB" %in% names(qc_flagged)) {
    cat("PeakdB:",
        qc_flagged$PeakdB[i],
        "\n")
  }
  
  if ("peak_fraction" %in% names(qc_flagged)) {
    cat("Fraction digital full scale:",
        round(qc_flagged$peak_fraction[i], 4),
        "\n")
  }
  
  if ("max_jump_fraction" %in% names(qc_flagged)) {
    cat("Maximum jump / full scale:",
        round(qc_flagged$max_jump_fraction[i], 4),
        "\n")
  }
  
  # Classification
  cat("\nAssign label:\n")
  cat("1 = no apparent overload\n")
  cat("2 = possible overload\n")
  cat("3 = clear overload\n")
  cat("4 = unsure\n")
  cat("s = skip\n")
  cat("q = quit and save\n")
  
  response <- readline("Choice: ")
  
  if (response == "q") {
    break
  }
  
  if (response == "s") {
    next
  }
  
  label <- switch(
    response,
    "1" = "no apparent overload",
    "2" = "possible overload",
    "3" = "clear overload",
    "4" = "unsure",
    NA_character_
  )
  
  qc_flagged$overload_label[i] <- label
  
  # Optional notes
  note <- readline(
    "Optional note (press Enter to leave blank): "
  )
  
  qc_flagged$review_notes[i] <- note
}


# ============================================================
# SAVE REVIEW RESULTS
# ============================================================

write.csv(
  qc_flagged,
  "Explosion_Clipping_QC_Reviewed.csv",
  row.names = FALSE
)

cat(
  "\nReview results saved to:",
  "Explosion_Clipping_QC_Reviewed.csv\n"
)