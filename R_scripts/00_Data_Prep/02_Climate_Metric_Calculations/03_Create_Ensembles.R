# DESCRIPTION: Create ensembles for RoC and climate velocity
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 02/08/2026


# Preliminaries -----------------------------------------------------------

# Load packages
library(here)
library(tidyverse)
library(terra)
library(hotrstuff)
library(purrr)

# Define parameters
MET <- "RoC" # RoC or velocity
VAR <- "intpp"
MODEL_LIST <- c("ACCESS-ESM1-5", "CMCC-ESM2", "MPI-ESM1-2-HR", "MPI-ESM1-2-LR", "NorESM2-LM") # model list for intpp
# MODEL_LIST <- c("ACCESS-ESM1-5", "CMCC-ESM2", "MPI-ESM1-2-HR", "MPI-ESM1-2-LR", "NorESM2-LM") # model list for o2os
# MODEL_LIST <- c("CMCC-ESM2") # model list for phos
# MODEL_LIST <- c("ACCESS-ESM1-5", "BCC-CSM2-MR", "CMCC-CM2-SR5", "CMCC-ESM2", "FGOALS-f3-L", "FGOALS-g3", "GFDL-ESM4", "GISS-E2-1-G", "MCM-UA-1-0", "MIROC6", "MPI-ESM1-2-HR", "MPI-ESM1-2-LR", "MRI-ESM2-0", "NorESM2-LM") # model list for tos
SCENARIO_LIST <- c("ssp126", "ssp245", "ssp370", "ssp585")

# Define directories
if(MET == "velocity") {
  INDIR <- here("Data", "Processed", "Raw_Metrics", "Velocity")
  FILLDIR <- here("Data", "Processed", "Filled", "Velocity")
  MSKDIR <- here("Data", "Processed", "Masked", "Velocity")
} else if(MET == "RoC") {
  INDIR <- here("Data", "Processed", "Raw_Metrics", "RoC", VAR)
  FILLDIR <- here("Data", "Processed", "Filled", "RoC", VAR)
  MSKDIR <- here("Data", "Processed", "Masked", "RoC", VAR)
}

# Make that all directories exist
if(!dir.exists(FILLDIR)){dir.create(FILLDIR, recursive = TRUE)}
if(!dir.exists(MSKDIR)){dir.create(MSKDIR, recursive = TRUE)}

OUTDIR <- here("Data", "Processed", "Ensemble")

# Load masks
glob_ras <- rast(here("Data", "global_raster.tif"))


# Change files to netcdf --------------------------------------------------

# List of files
combs <- list.files(INDIR, pattern = "*.tif", full.names = FALSE)

pncdf <- function(x) {

  # Load file
  rw <- here(INDIR, x) %>%
    rast()

  # Save file
  new_name <- str_split(x, pattern = "[.]") %>%
    unlist()

  if(MET == "velocity") {
    writeCDF(rw,
             filename = here(INDIR, paste0(new_name[1], ".nc")),
             varname = c("voccMag", "voccAng", "climatology"),
             overwrite = TRUE,
             split = TRUE,
             gridmap = c("grid_mapping_name=latitude_longitude"))
  } else if(MET == "RoC") {
    writeCDF(rw,
             filename = here(INDIR, paste0(new_name[1], ".nc")),
             varname = c("slpTrends", "seTrends", "sigTrends"),
             overwrite = TRUE,
             split = TRUE,
             gridmap = c("grid_mapping_name=latitude_longitude"))
  }

}

walk(combs, pncdf)

# Fill NAs then mask ----------------------------------------------------------------

# List of files
files <- list.files(INDIR, pattern = "*.nc", full.names = FALSE)

pfill_mask <- function(x) {

  # Fill NAs
  cdo_code <- paste0("cdo setmisstodis,4 ", here(INDIR, x), " ", here(FILLDIR, x))
  system(cdo_code)

  # Load filled NAs
  rw <- here(FILLDIR, x) %>%
    rast()

  # Then mask
  msk <- rw * glob_ras

  # Save masked
  if(MET == "velocity") {
    writeCDF(msk,
             filename = here(MSKDIR, x),
             varname = c("voccMag", "voccAng", "climatology"),
             overwrite = TRUE,
             split = TRUE,
             gridmap = c("grid_mapping_name=latitude_longitude"))
  } else if(MET == "RoC") {
    writeCDF(msk,
             filename = here(MSKDIR, x),
             varname = c("slpTrends", "seTrends", "sigTrends"),
             overwrite = TRUE,
             split = TRUE,
             gridmap = c("grid_mapping_name=latitude_longitude"))
  }

}

walk(files, pfill_mask)

# Make ensemble -----------------------------------------------------------

pmake_ensemble <- function(s) {

  pload_files <- function(x, # model
                          y # scenario
  ) {
    # Load files
    if(MET == "RoC") {
      rw <- here(MSKDIR, paste0(VAR, "_", x, "_", y, "_temporal_trend.nc")) %>%
        rast()
    } else if (MET == "velocity") {
      rw <- here(MSKDIR, paste0("tos", "_", x, "_", y, "_velocity.nc")) %>%
        rast()
    }

    return(rw)
  }

  ens <- pmap(expand.grid(x = MODEL_LIST, y = s), pload_files) %>%
    sds() %>%
    app(., median, na.rm = TRUE)

  # Save file
  if(MET == "RoC") {
    writeRaster(ens, here(OUTDIR, paste0(VAR, "_ensemble_", s, "_temporal_trend.tif")), filetype = "GTiff", overwrite = TRUE)
  } else if(MET == "velocity") {
    writeRaster(ens, here(OUTDIR, paste0("tos", "_ensemble_", s, "_velocity.tif")), filetype = "GTiff", overwrite = TRUE)
  }

}

walk(SCENARIO_LIST, pmake_ensemble)

