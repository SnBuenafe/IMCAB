# DESCRIPTION: Download ESM outputs
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 30/10/2026

# Preliminaries -----------------------------------------------------------

# Load libraries
library(hotrstuff)
library(here)
library(tidyverse)

# Define variable
variable_list <- c("tos", "tob", "phos", "o2os", "intpp")

# Define library
OUTDIR <- here("Data", "Processed", "Downloaded_ESMs")

# Download ESM ------------------------------------------------------------

# purrr function
pfxn <- function(var) {

  INDIR <- here("Data", "Raw", var)

  htr_download_ESM(
  hpc = NA,
  indir = INDIR,
  outdir = OUTDIR,
  quiet = FALSE,
  security = FALSE
  )

}

walk(variable_list, pfxn)