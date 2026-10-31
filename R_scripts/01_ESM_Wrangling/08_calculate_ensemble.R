# DESCRIPTION: Calculate the ensemble median
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 31/10/2026


# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(terra)
library(tidyterra)

# Parameters
variable_list <- c("tos", "tob", "phos", "o2os", "intpp")
scenario_list <- c("ssp126", "ssp245", "ssp370", "ssp585")
timeframes <- c("near-future", "far-future")

# Directories
ENS_DIR <- here("Data", "Processed", "Ensemble_Median")

# Do everything across scenarios and timeframes
pscenarios <- function(scenario, timeframe, variable) {

  # Define more directories
  MOD_DIR <- here("Data", "Processed", "Raw_Metrics", variable)

  # Calculating ensemble median + sd for the near-future ----------------------------------------

  if(variable %in% c("tos", "tob")) {
    files <- list.files(here(MOD_DIR)) %>%  # list files in the input directory
      keep(., \(x) str_detect(x, timeframe) && str_detect(x, scenario) && str_detect(x, variable))
  } else {
    files <- list.files(here(MOD_DIR)) %>%  # list files in the input directory
      keep(., \(x) str_detect(x, scenario) && str_detect(x, variable))
  }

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

  # TODO: DELETE
  if(variable %in% c("tos", "tob")) {
    writeRaster(ens, filename = here(ENS_DIR, paste0(variable, "_ensemble_", scenario, "_", timeframe, "_roc.tif")), filetype = "GTiff", overwrite = TRUE)
    # writeCDF(ens, filename = here(ENS_DIR, paste0(variable, "_ensemble_", scenario, "_", timeframe, "_temporal_trend.nc")), varname = c("MMEnsemble_Median", "MMEnsemble_SD"), # save
    #       overwrite = TRUE,
    #       split = TRUE,
    #       gridmap = c("grid_mapping_name=latitude_longitude"))
  } else {
    writeRaster(ens, filename = here(ENS_DIR, paste0(variable, "_ensemble_", scenario, "_roc.tif")), filetype = "GTiff", overwrite = TRUE)
    # writeCDF(ens, filename = here(ENS_DIR, paste0(variable, "_ensemble_", scenario, "_temporal_trend.nc")), varname = c("MMEnsemble_Median", "MMEnsemble_SD"), # save
    #       overwrite = TRUE,
    #       split = TRUE,
    #       gridmap = c("grid_mapping_name=latitude_longitude"))
  }


}

l <- expand_grid(scenario = scenario_list,
  timeframe = timeframes,
  variable = variable_list)
pwalk(l, pscenarios)


# Try plotting -----------------------------------------------------------

variable <- "phos"
scenario <- "ssp126"
x <- here(ENS_DIR, paste0(variable, "_ensemble_", scenario, "_roc.tif")) %>% 
  rast()
plot(x)

variable <- "tob"
scenario <- "ssp245"
timeframe <- "near-future"
x <- here(ENS_DIR, paste0(variable, "_ensemble_", scenario, "_", timeframe, "_roc.tif")) %>% 
  rast()
plot(x)
