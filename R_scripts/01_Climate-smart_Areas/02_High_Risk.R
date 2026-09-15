# DESCRIPTION: Identify high climate risk areas using rate of climate warming and the feature approach
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 4/08/2026


# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
library(tidyterra)
library(here)
library(terra)

# Define directories
INDIR <- here("Data", "Processed", "Ensemble")
OUTDIR <- here("Data", "Climate-smart_Areas")

# Load helper functions
source(here("R_scripts", "01_Climate-smart_Areas", "fFeature_CSapproach.R"))

# Load N. Atl raster
natl <- here("Data", "natl_raster.tif") %>%
  rast()

# Define parameters
PERCENTILE <- 95 # using the upper 30th percentile threshold akin to 30x30 targets
SCENARIO_LIST <- c("ssp126", "ssp245", "ssp370", "ssp585")

# High climate risk areas: Global thresholds --------------------------------------

# Defining high climate risk areas using rate of climate warming (within the upper 30th percentile)

# looping across scenarios
pclimate_risk_global <- function(x) {

  # Load metric
  metric <- here(INDIR, paste0("tos_ensemble_", x, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("slpTrends") # subset raster

  cr <- fFeature_CSapproach(PERCENTILE,
                            metric,
                            direction = 1 # high values = climate-smart
  )

  writeRaster(cr, filename = here("Data", "Climate-smart_Areas", paste0("climate_risk_global_", x, "_warming.tif")), overwrite = TRUE) # save raster

}

walk(SCENARIO_LIST, pclimate_risk_global) # loop across scenarios

# High climate risk areas: N.Atl thresholds ---------------------------------------

# Defining high climate risk areas using rate of climate warming (within the upper 30th percentile)

# looping across scenarios
pclimate_risk_natl <- function(x) {

  # Load metric
  metric <- here(INDIR, paste0("tos_ensemble_", x, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("slpTrends") %>% # subset raster
    crop(., natl, mask = TRUE) # cropping to just the north atlantic

  cr <- fFeature_CSapproach(PERCENTILE,
                            metric,
                            direction = 1 # high values = climate-smart
  )

  writeRaster(cr, filename = here("Data", "Climate-smart_Areas", paste0("climate_risk_natl_", x, "_warming.tif")), overwrite = TRUE) # save raster

}

walk(SCENARIO_LIST, pclimate_risk_natl) # loop across scenarios
