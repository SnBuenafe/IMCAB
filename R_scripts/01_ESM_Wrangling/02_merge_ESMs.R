# DESCRIPTION: Merge ESM outputs into one file
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 28/07/2026


# Preliminaries -----------------------------------------------------------

# Load packages
library(hotrstuff) # make sure dev version is installed
library(here)
library(tictoc)

tic()
cat("Beginning merging\n")

# Define directories
INDIR <- here("Data", "Processed", "Downloaded_ESMs")
OUTDIR <- here("Data", "Processed", "Merged")

# Merge files -------------------------------------------------------------

htr_merge_files(
  hpc = NA,
  indir = INDIR,
  outdir = OUTDIR,
  year_start = 2015,
  year_end = 2100
)

cat("Finished merging")
toc()
