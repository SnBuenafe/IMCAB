# DESCRIPTION: Calculate RoC for tos, o2os, phos, and intpp
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 01/08/2026


# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(VoCC)
library(terra)
library(purrr)

# Define variable
VAR <- "intpp"

# Define directories
INDIR <- here("Data", "Processed", "Regridded", VAR)
OUTDIR <- here("Data", "Processed", "Raw_Metrics", "RoC", VAR)

# Make that all directories exist
if(!dir.exists(OUTDIR)){dir.create(OUTDIR, recursive = TRUE)}

# Load global grid
glob_ras <- here("Data", "global_raster.tif") %>%
  rast()


# Calculate RoC across all model-scenario combinations --------------------

combs <- list.files(INDIR, full.names = FALSE)

# purrr function
pcalc_roc <- function(x) {

  rw <- here(INDIR, x) %>%
    rast()

  tt <- tempTrend(rw, th = 10) # calculate RoC

  # Save file
  fn <- str_split(x, pattern = "_") %>%
    unlist()
  new_name <- paste0(fn[1], "_", fn[3], "_", fn[4], "_", "temporal_trend.tif")
  writeRaster(tt, here(OUTDIR, new_name), filetype = "GTiff", overwrite = TRUE) # save file
}

walk(combs, pcalc_roc)
