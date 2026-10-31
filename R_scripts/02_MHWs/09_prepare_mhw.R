# DESCRIPTION: Calculate sum of cumulative MHW intensities for 2015-2100
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 2/08/2026

# Preliminaries -----------------------------------------------------------

# Load packages
library(here)
library(tidyverse)
library(terra)
library(hotrstuff)
library(purrr)

# Define directories
INDIR <- here("Data", "Raw", "MHW_Intensity")
OUTDIR <- here("Data", "Processed", "Ensemble_Median") # just save the masked files here so all metrics are in the same folder

# Define parameters
SCENARIO_LIST <- c("ssp126", "ssp245", "ssp370", "ssp585")

# Load masks
glob_ras <- rast(here("Data", "global_raster.tif"))


# Subset and mask ---------------------------------------------------------

psubset_mask <- function(x) {

  # Load file
  rw_mhw <- here(INDIR, paste0("tos_Oyear_ensemble_", x, "_r1i1p1f1_MHWintensity_1982-2100.nc")) %>%
    rast() %>%
    subset(time(.) >= as.Date("2015-01-01")) %>% # subset raster
    app(sum, na.rm = TRUE) # get the sum of cumulative MHW intensity

  # mask file
  msk <- rw_mhw * glob_ras

  # save file
  new_name <- paste0("mhw_ensemble_", x, "_sum_mhw_intensity.tif")
  writeRaster(msk, here(OUTDIR, new_name), filetype = "GTiff", overwrite = TRUE)

}

walk(SCENARIO_LIST, psubset_mask)