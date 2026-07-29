# DESCRIPTION: Make sure that leap years are 'fixed'
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 28/07/2026


# PRELIMINARIES -----------------------------------------------------------

# Load packages
library(hotrstuff)
library(tictoc)
library(here)

tic()
cat("Beginning fishing calendar\n")

# Define directories
INDIR <- here("Data", "Processed", "Merged")

# Fix calendar ------------------------------------------------------------

htr_fix_calendar(
  hpc = NA,
  indir = INDIR
)

cat("Finished fixing calendar")
toc()
