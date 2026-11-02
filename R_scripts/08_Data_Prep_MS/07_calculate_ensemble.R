# DESCRIPTION: Calculate the ensemble median
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 15/09/2026


# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(terra)
library(tidyterra)

# Parameters
variable <- "tob" # tob
scenario_list <- c("ssp126", "ssp245", "ssp370", "ssp585")
timeframes <- c("near-future", "far-future")

# Directories
MOD_DIR <- here("Data", "Processed", "Raw_Metrics", "RoC", variable)
ENS_DIR <- here("Data", "Processed", "Ensemble_Median")

# Do everything across scenarios and timeframes
pscenarios <- function(scenario, timeframe) {

  # Calculating ensemble median + sd for the near-future ----------------------------------------

  files <- list.files(here(MOD_DIR)) %>%  # list files in the input directory
    keep(., \(x) str_detect(x, timeframe) && str_detect(x, scenario))

  pload_files <- function(file) {

    r <- here(MOD_DIR, file) %>%
      rast() %>%
      subset(1) # subset the first layer

    split_name <- file %>%
      str_split(., pattern = "_") %>%
      unlist()

    names(r) <- split_name[2]

    return(r)

  }

  mmens <- map(files, pload_files) %>%
    reduce(c)

  # Calculate the ensemble median
  ens_med <- app(mmens, "median", na.rm = TRUE)

  # Calculate the SD
  ens_sd <- app(mmens, "sd", na.rm = TRUE)

  ens <- c(ens_med, ens_sd)
  names(ens) <- c("MMEnsemble_Median", "MMEnsemble_SD")

  writeCDF(ens, filename = here(ENS_DIR, paste0(variable, "_ensemble_", scenario, "_", timeframe, "_temporal_trend.nc")), varname = c("MMEnsemble_Median", "MMEnsemble_SD"), # save
           overwrite = TRUE,
           split = TRUE,
           gridmap = c("grid_mapping_name=latitude_longitude"))

}

l <- expand_grid(scenario = scenario_list,
                 timeframe = timeframes)
pwalk(l, pscenarios)
