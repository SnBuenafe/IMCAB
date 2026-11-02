# DESCRIPTION: Calculate the rate of climate warming per model (surface and bottom)
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 15/09/2026

# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(VoCC)
library(terra)
library(purrr)

# Define variable
VAR <- "tos" # tos

# Define directories
INDIR <- here("Data", "Processed", "Sliced", VAR)
OUTDIR <- here("Data", "Processed", "Raw_Metrics", "RoC", VAR)

# Make that all directories exist
if(!dir.exists(OUTDIR)){dir.create(OUTDIR, recursive = TRUE)}

# Calculate RoC across all model-scenario combinations --------------------

combs <- list.files(INDIR, full.names = FALSE)

# purrr function
pcalc_roc <- function(x) {

  # Set time frames
  if(str_detect(x, pattern = "20150101-20501231")) {
    timeframe <- "near-future"
  } else if(str_detect(x, pattern = "20510101-21001231")) {
    timeframe <- "far-future"
  } else {
    stop("\nWrong time frame!")
  }

  rw <- here(INDIR, x) %>%
    rast()

  tt <- tempTrend(rw, th = 10) # calculate RoC

  # Save file
  fn <- str_split(x, pattern = "_") %>%
    unlist()
  new_name <- paste0(fn[1], "_", fn[3], "_", fn[4], "_", timeframe, "_temporal_trend.tif")
  writeRaster(tt, here(OUTDIR, new_name), filetype = "GTiff", overwrite = TRUE) # save file
}

walk(combs, pcalc_roc)
