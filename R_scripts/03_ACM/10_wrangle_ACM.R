# DESCRIPTION: Wrangling Atlantic Canada Model (ACM)
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 31/10/2026


# Preliminaries -----------------------------------------------------------

# Load packages
library(here)
library(tidyverse)
library(terra)
library(tidyterra)
library(hotrstuff)

# Define directories
ACM_DIR <- here("Data", "Raw", "ACM_proj4", "ACM_Raw")
OUTDIR <- here("Data", "Processed", "ACM")

if(!dir.exists(OUTDIR)){dir.create(OUTDIR, recursive = TRUE)} # create directory if needed

# Load helper functions
source(here("R_scripts", "01_Climate-smart_Areas", "fFeature_CSapproach.R"))

# Load N. Atl raster
natl <- here("Data", "natl_raster.tif") %>%
  rast()

# Regrid ACM --------------------------------------------------------------

htr_regrid_esm(
  hpc = NA,
  indir = ACM_DIR,
  outdir = here(OUTDIR, "Regridded"),
  cell_res = 0.1, # 0.1 degree resolution
  layer = "merged"
)

# Slice to periods --------------------------------------------------------

# Loop across files
files <- list.files(here(OUTDIR, "Regridded"))
if(!dir.exists(file.path(OUTDIR, "Sliced"))){dir.create(file.path(OUTDIR, "Sliced"), recursive = TRUE)} # create directory if needed

pslice <- function(file) {

  # File name
  file_split <- file %>%
    str_split(pattern = "_") %>%
    unlist()

  # Slice to 2015-2050 (near-future)
  cdo_code <- paste0("cdo selyear,2015/2050 ", OUTDIR, "/Regridded/", file, " ", OUTDIR, "/Sliced/", paste0(file_split[1:4], collapse = "_"), "_near-future.nc")
  system(cdo_code)

  # Slice to 2051-2100 (far-future)
  cdo_code <- paste0("cdo selyear,2051/2100 ", OUTDIR, "/Regridded/", file, " ", OUTDIR, "/Sliced/", paste0(file_split[1:4], collapse = "_"), "_far-future.nc")
  system(cdo_code)


}

walk(files, pslice)

