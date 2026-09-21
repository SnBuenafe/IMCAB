# DESCRIPTION: Regrid all ESMs to 0.25 x 0.25 degree resolution
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 15/09/2026


# PRELIMINARIES -----------------------------------------------------------

# Load packages
library(hotrstuff)
library(tictoc)
library(here)

tic()
cat("Beginning regridding\n")

# Define parameters
VAR <- "tob" # tos

# Define directories
IN_DIR <- here("Data", "Processed", "Merged")
OUT_DIR <- here("Data", "Processed", "Regridded", VAR)

if(!dir.exists(OUT_DIR)){dir.create(OUT_DIR, recursive = TRUE)}

# Regridding climate models -----------------------------------------------

htr_regrid_esm(
  hpc = NA,
  indir = IN_DIR,
  outdir = OUT_DIR,
  cell_res = 0.25,
  layer = "merged"
)

cat("Finished regridding")
toc()
