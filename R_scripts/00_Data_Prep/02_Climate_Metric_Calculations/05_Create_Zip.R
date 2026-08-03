# DESCRIPTION: Creating .zip file for Kris
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 02/08/2026

library(zip)
library(here)

zip_files <- list(here("Data", "global_raster.tif"),
                  here("Data", "natl_raster.tif"),
                  list.files(here("Data", "Processed", "Ensemble"), pattern = "*_sum_mhw_intensity.tif", full.names = TRUE),
                  list.files(here("Data", "Processed", "Ensemble"), pattern = "*_temporal_trend.tif", full.names = TRUE)) %>%
  unlist()

zipr(here("Data", "Climate_Adaptation_Hotspots.zip"), zip_files)
