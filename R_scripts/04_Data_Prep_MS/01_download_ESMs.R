# DESCRIPTION: Download ESMs (`tob` and `tos`)
# Written by: Tin Buenafe
# Last modified: 14/09/2026

# Preliminaries -----------------------------------------------------------

# Load libraries
library(hotrstuff)
library(here)

# Define variable
variable <- "tob"

# Define library
INDIR <- here("Data", "Raw", variable)
OUTDIR <- here("Data", "Processed", "Downloaded_ESMs")

# Download ESM ------------------------------------------------------------

htr_download_ESM(
  hpc = NA,
  indir = INDIR,
  outdir = OUTDIR,
  quiet = FALSE,
  security = FALSE
)
