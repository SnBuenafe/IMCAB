# DESCRIPTION: Regrid all ESMs to 0.25 x 0.25 degree resolution
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 30/10/2026

# PRELIMINARIES -----------------------------------------------------------

# Load packages
library(hotrstuff)
library(tictoc)
library(here)

tic()
cat("Beginning regridding\n")

# Define parameters
variables <- c("tos", "tob", "phos", "o2os", "intpp")

# Define directories
IN_DIR <- here("Data", "Processed", "Merged")

# Regridding climate models -----------------------------------------------

# purrr function
pfxn <- function(var) {

  OUT_DIR <- here("Data", "Processed", "Regridded", var)
  if(!dir.exists(OUT_DIR)){dir.create(OUT_DIR, recursive = TRUE)}

  htr_regrid_esm(
  hpc = NA,
  indir = IN_DIR,
  outdir = OUT_DIR,
  cell_res = 0.25,
  layer = "merged"
  )

}

walk(variables, pfxn)

cat("Finished regridding")
toc()
