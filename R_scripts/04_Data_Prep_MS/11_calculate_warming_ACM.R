# DESCRIPTION: Calculate climate warming from the ACM
# Note: Needed to run this on the HPC because of memory
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 16/09/2026

# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
# library(here)
library(VoCC)
library(terra)
library(purrr)

# Define directories
# INDIR <- here("Data", "ACM", "Sliced")
# OUTDIR <- here("Data", "ACM", "Raw_Metrics")
TMPDIR <- Sys.getenv("TMPDIR")
OUTDIR <- file.path(TMPDIR, "results")

# Make that all directories exist
if(!dir.exists(OUTDIR)){dir.create(OUTDIR, recursive = TRUE)}

# Define arguments
args <- commandArgs(trailingOnly = TRUE)
INDIR <- args[1] # ACM input directory

# Calculate RoC across all model-scenario combinations --------------------

combs <- list.files(INDIR, full.names = FALSE)

# purrr function
pcalc_roc <- function(x) {

  rw <- file.path(INDIR, x) %>%
    rast()

  tt <- tempTrend(rw, th = 10) # calculate RoC

  # Save file
  fn <- str_split(x, pattern = ".nc") %>%
    unlist()
  new_name <- paste0(fn[1], "_temporal_trend.tif")
  writeRaster(tt, file.path(OUTDIR, new_name), filetype = "GTiff", overwrite = TRUE) # save file
}

walk(combs, pcalc_roc)
