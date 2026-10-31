# DESCRIPTION: Slice to periods (2015-2050, 2051-2100)
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 30/10/2026


# Preliminaries -----------------------------------------------------------

# Load packages
library(here)
library(hotrstuff)
library(tidyverse)

# Define parameters
variable_list <- c("tos", "tob") # only for surface and bottom temperatures

pfxn <- function(variable) {

  # Directory
  REGRIDDED_DIR <- here("Data", "Processed", "Regridded", variable)
  OUT_DIR <- here("Data", "Processed", "Sliced", variable)

  if(!dir.exists(OUT_DIR)){dir.create(OUT_DIR, recursive = TRUE)}

  # Slice to periods --------------------------------------------------------

  # Slice to 2015-2050
  htr_slice_period(
    hpc = NA,
    indir = REGRIDDED_DIR,
    outdir = OUT_DIR,
    freq = "Omon",
    scenario = "ssp",
    year_start = 2015,
    year_end = 2050,
    overwrite = FALSE # so we don't delete previous stuff
  )

  # Slice to 2051-2100
  htr_slice_period(
    hpc = NA,
    indir = REGRIDDED_DIR,
    outdir = OUT_DIR,
    freq = "Omon",
    scenario = "ssp",
    year_start = 2051,
    year_end = 2100,
    overwrite = FALSE # so we don't delete previous stuff
  )

}

walk(variable_list, pfxn)
