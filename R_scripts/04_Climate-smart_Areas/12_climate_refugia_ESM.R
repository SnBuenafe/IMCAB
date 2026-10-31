# DESCRIPTION: Create refugia layers using global ESMs
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 16/09/2026

# Preliminaries -----------------------------------------------------------

# Load packages
library(here)
library(tidyverse)
library(terra)
library(tidyterra)

# Define directories
INDIR <- here("Data", "Processed", "Ensemble_Median")
OUTDIR <- here("Data", "Climate-smart_Areas")

if(!dir.exists(OUTDIR)){dir.create(OUTDIR, recursive = TRUE)} # create directory if needed

# Load helper functions
source(here("R_scripts", "04_Climate-smart_Areas", "fFeature_CSapproach.R"))

# Load N. Atl raster
natl <- here("Data", "natl_raster.tif") %>%
  rast()

# Define parameters
VARIABLE <- "tos" # tos, tob
PERCENTILE <- 10
SCENARIO_LIST <- c("ssp126", "ssp245", "ssp370", "ssp585")
TIMEFRAMES <- c("near-future", "far-future")


# Identifying climate refugia ---------------------------------------------
# Note: Thresholds are set within the N.Atl
# Define climate refugia as areas of low climate warming

# looping across scenarios and time frames
pclimate_refugia_natl <- function(x, y) {

  # Load metric
  metric <- here(INDIR, paste0(VARIABLE, "_ensemble_", x, "_", y, "_roc.tif")) %>%
    rast() %>%
    subset("MMEnsemble_Median") %>% # subset raster
    crop(., natl, mask = TRUE) # cropping to just the north atlantic

  cr <- fFeature_CSapproach(PERCENTILE,
                            metric,
                            direction = -1 # low values = climate-smart
  )

  writeRaster(cr, filename = here(OUTDIR, paste0("climate_refugia_ESM_", VARIABLE, "_", x, "_", y, ".tif")), overwrite = TRUE) # save raster

}

l <- expand_grid(x = SCENARIO_LIST,
                 y = TIMEFRAMES)
pwalk(l, pclimate_refugia_natl) # loop across scenarios & time frames
