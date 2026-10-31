# DESCRIPTION: Identify refugia using the Atlantic Climate Model (ACM)
# Written by: Tin Buenafe
# Last modified: 16/09/2026

# Preliminaries -----------------------------------------------------------

# Load packages
library(here)
library(tidyverse)
library(terra)
library(tidyterra)

# Define directories
INDIR <- here("Data", "Processed", "Raw_Metrics", "ACM")
OUTDIR <- here("Data", "Climate-smart_Areas")

if(!dir.exists(OUTDIR)){dir.create(OUTDIR, recursive = TRUE)} # create directory if needed

# Load helper functions
source(here("R_scripts", "04_Climate-smart_Areas", "fFeature_CSapproach.R"))

# Define parameters
PERCENTILE <- 10
TIMEFRAMES <- c("near-future", "far-future")
VARIABLES <- c("bottom", "surface")

# Identifying climate refugia ---------------------------------------------
# Note: Thresholds are set within the extent of the ACM
# Define climate refugia as areas of low climate warming

# looping across scenarios and time frames
pclimate_refugia_natl <- function(timeframe, variable) {


  # Load metric
  metric <- here(INDIR, paste0("ACM_temp_", variable, "_monmean_", timeframe, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("slpTrends") %>%
    trim()

  cr <- fFeature_CSapproach(PERCENTILE,
                            metric,
                            direction = -1 # low values = climate-smart
  )

  if(variable == "bottom") {
    VARIABLE <- "tob"
  } else if(variable =="surface") {
    VARIABLE <- "tos"
  } else {
    stop("\nWrong variables!")
  }

  writeRaster(cr, filename = here(OUTDIR, paste0("climate_refugia_ACM_", VARIABLE, "_", timeframe, "_temporal_trend.tif")), overwrite = TRUE) # save raster

}

l <- expand_grid(timeframe = TIMEFRAMES,
                 variable = VARIABLES)
pwalk(l, pclimate_refugia_natl)