# DESCRIPTION: Fill and mask ensemble files
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 30/10/2026

# Preliminaries -----------------------------------------------------------

# Load packages
library(here)
library(tidyverse)
library(terra)

# Parameters
variable_list <- c("intpp", "phos", "o2os", "tob", "tos")

# Directories
TMPDIR <- here("Data", "tmp")

if(!dir.exists(TMPDIR)){dir.create(TMPDIR, recursive = TRUE)} # create directory if needed


# Load mask
mask <- here("Data", "global_raster.tif") %>%
  rast()

pfxn <- function(variable) {

  # Define more directories
  INDIR <- here("Data", "Processed", "Raw_Metrics", variable)
  OUTDIR <- here("Data", "Processed", "Filled_and_Masked", variable)

  # Create directory if needed
  if(!dir.exists(OUTDIR)){dir.create(OUTDIR, recursive = TRUE)}

  # List files
  files <- list.files(INDIR) %>%
    keep(., \(x) str_detect(x, pattern = variable) && str_detect(x, pattern = ".nc"))


  # Fill and mask across files ----------------------------------------------

  pfill_and_mask <- function(file) {

    # Fill missing values -----------------------------------------------------

    fill_code <- paste0("cdo setmisstodis,4 ", INDIR, "/", file, " ", TMPDIR, "/tmp.nc")
    system(fill_code)

    # Mask layers -------------------------------------------------------------

    # Load file
    r <- here(TMPDIR, "tmp.nc") %>%
      rast()

    r_msked <- r * mask # mask

    # Save files --------------------------------------------------------------

    file_split <- file %>%
      str_split(pattern = ".nc") %>%
      unlist()

    writeRaster(r_msked, filename = here(OUTDIR, paste0(file_split[1], ".tif")), overwrite = TRUE)

    # Remove files ------------------------------------------------------------

    remove_code <- paste0("rm ", TMPDIR, "/*")
    system(remove_code)

  }

  walk(files, pfill_and_mask)


}

walk(variable_list, pfxn)
