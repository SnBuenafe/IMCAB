# DESCRIPTION: Identify potential stepping stones
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 07/08/2026


# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(terra)
library(tidyterra)


# Define directories
DIR <- here("Data", "Future_biodiversity_layers")

# Define parameters
SCENARIO_LIST <- c("ssp126", "ssp245", "ssp370", "ssp585")

# Load N.Atl bounds
natl <- here("Data", "natl_raster.tif") %>%
  rast()

# Load current raster
current <- here(DIR, "current_biodiversity_full_stack_natl.tif") %>%
  rast()

# List of AphiaIDs in the N.Atl
aphia_ids <- names(current)


# Find potential stepping stones ------------------------------------------

ploop_scenarios <- function(x) {

  pspecies <- function(y) {

    # Subset future habitats per species

    # Subset current
    c <- current %>%
      subset(y)

    # Load near-future
    nf <- here(DIR, paste0("future_near-future_biodiversity_full_stack_natl_", x, ".tif")) %>%
      rast() %>%
      subset(y)

    # Load mid-century
    mc <- here(DIR, paste0("future_mid-future_biodiversity_full_stack_natl_", x, ".tif")) %>%
      rast() %>%
      subset(y)

    # Load end-of-century
    eoc <- here(DIR, paste0("future_far-future_biodiversity_full_stack_natl_", x, ".tif")) %>%
      rast() %>%
      subset(y)

    # Combine all the layers
    comb <- c(c, nf, mc, eoc)
    names(comb) <- c(paste0(y, "_current"), paste0(y, "_near-future"), paste0(y, "_mid-future"), paste0(y, "_far-future")) # change names

    # Now identify which areas are potential stepping stones
    ss <- comb %>%
      mutate(stepping_stone = case_when(!!sym(paste0(y, "_far-future")) == 0 & !!sym(paste0(y, "_current")) == 0 & (!!sym(paste0(y, "_near-future")) == 1 | !!sym(paste0(y, "_mid-future")) == 1) ~ 1,
                                        TRUE ~ NA)) %>%  # not current and not future
      subset("stepping_stone")

    names(ss) <- y

    return(ss)

  }

  stepping_stones <- map(aphia_ids, pspecies)

  stepping_stones_full <- stepping_stones %>%
    rast()

  writeRaster(stepping_stones_full, filename = here(DIR, paste0("stepping_stones_full_stack_natl_", x, ".tif"))) # save full stack

  stepping_stones_summ <- stepping_stones_full %>%
    app(., "sum", na.rm = TRUE) # get a richness of stepping stones

  writeRaster(stepping_stones_summ, filename = here(DIR, paste0("stepping_stones_richness_natl_", x, ".tif"))) # save 'richness'/tally of stepping stones

}

walk(SCENARIO_LIST, ploop_scenarios)
