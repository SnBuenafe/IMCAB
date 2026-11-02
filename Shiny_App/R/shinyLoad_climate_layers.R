# DESCRIPTION: Loading climate layers areas in Shiny App
# Written by: Tin Buenafe
# Last modified: 02/11/2026


# Preliminaries ----------------------------------------------------------

# Load packages
library(here)
library(terra)
library(tidyverse)

shinyLoad_climate_layers <- function(climate_layer, scenario, domain, timeframe) {

  # Load file
  if(climate_layer %in% c("phos", "o2os", "intpp")) {
    cl <- here("Data", "Processed", "Ensemble_Median", paste0(climate_layer, "_ensemble_", scenario, "_roc.tif")) %>% 
      rast() %>% 
      subset("MMEnsemble_Median") %>% 
      crop(., natl, mask = TRUE)
  } else if(climate_layer %in% c("temperature")) {
    cl <- here("Data", "Processed", "Ensemble_Median", paste0(domain, "_ensemble_", scenario, "_", timeframe, "_roc.tif")) %>% 
      rast() %>% 
      subset("MMEnsemble_Median") %>% 
      crop(., natl, mask = TRUE)
  } else if(climate_layer == "mhw") {
    cl <- here("Data", "Processed", "Ensemble_Median", paste0(mh, "_ensemble_", scenario, "_sum_mhw_intensity.tif")) %>% 
      rast() %>% 
      crop(., natl, mask = TRUE)
  }

  names(cl) <- "climate"

  return(cl)

}