# DESCRIPTION: Identify climate refugia using climate velocity and the feature approach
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
PERCENTILE <- 5 # using a 30th percentile threshold akin to 30x30 targets
SCENARIO_LIST <- c("ssp126", "ssp245", "ssp370", "ssp585")

# Climate refugia: Global thresholds --------------------------------------

# Defining climate refugia as areas of slow climate velocity (within the 30th percentile)

# looping across scenarios
pclimate_refugia_global <- function(x) {

  # Load metric
  metric <- here(INDIR, paste0("tos_ensemble_", x, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("slpTrends") # subset raster

  cr <- fFeature_CSapproach(PERCENTILE,
                            metric,
                            direction = -1 # low values = climate-smart
                            )

  writeRaster(cr, filename = here("Data", "Climate-smart_Areas", paste0("climate_refugia_global_", x, "_temporal_trend.tif")), overwrite = TRUE) # save raster

}

walk(SCENARIO_LIST, pclimate_refugia_global) # loop across scenarios

# Climate refugia: N.Atl thresholds ---------------------------------------

# Define climate refugia as areas of slow climate velocity (within the 30th percentile)

# looping across scenarios
pclimate_refugia_natl <- function(x) {

  # Load metric
  metric <- here(INDIR, paste0("tos_ensemble_", x, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("slpTrends") %>% # subset raster
    crop(., natl, mask = TRUE) # cropping to just the north atlantic

  cr <- fFeature_CSapproach(PERCENTILE,
                            metric,
                            direction = -1 # low values = climate-smart
  )

  writeRaster(cr, filename = here("Data", "Climate-smart_Areas", paste0("climate_refugia_natl_", x, "_temporal_trend.tif")), overwrite = TRUE) # save raster

}

walk(SCENARIO_LIST, pclimate_refugia_natl) # loop across scenarios
