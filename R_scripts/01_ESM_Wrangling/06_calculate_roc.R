# DESCRIPTION: Calculate the rate of change per variable-model combination
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 30/10/2026

# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(VoCC)
library(terra)
library(purrr)

# Define variable
variable_list <- c("tos", "tob") #, "phos", "o2os", "intpp")

pfxn <- function(var) {

  # Define directories
  if(var %in% c("tos", "tob")) {
    INDIR <- here("Data", "Processed", "Sliced", var)
  } else {
    INDIR <- here("Data", "Processed", "Regridded", var)
  }
  
  OUTDIR <- here("Data", "Processed", "Raw_Metrics", var)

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
    if(var %in% c("tos", "tob")) {
      new_name <- paste0(fn[1], "_", fn[3], "_", fn[4], "_", timeframe, "_temporal_trend")
    } else {
      new_name <- paste0(fn[1], "_", fn[3], "_", fn[4], "_temporal_trend")
    }

    writeRaster(tt, here(OUTDIR, paste0(new_name, ".tif")), filetype = "GTiff", overwrite = TRUE) # save file
    writeCDF(tt, here(OUTDIR, paste0(new_name, ".nc")), varname = c("MMEnsemble_Median", "MMEnsemble_SD"), # save
          overwrite = TRUE,
          split = TRUE,
          gridmap = c("grid_mapping_name=latitude_longitude"))
    }

    walk(combs, pcalc_roc)

}

walk(variable_list, pfxn)