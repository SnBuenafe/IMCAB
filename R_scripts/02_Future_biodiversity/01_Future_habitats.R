# DESCRIPTION: Prepare summaries from trajectory models
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 07/08/2026

# Doing this analysis for just 1 ESM (ACCESS-ESM1-5) and just the epipelagic
# But doing this across all emission scenarios


# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(terra)
library(tidyterra)

# Define directories
INDIR <- here("Data", "Raw", "Climate_Trajectory_Models")
OUTDIR <- here("Data", "Future_biodiversity_layers")

# Define parameters
SCENARIO_LIST <- c("ssp126", "ssp245", "ssp370", "ssp585")
MODEL <- "ACCESS-ESM1-5"
DOMAIN <- "epipelagic"

# Load N.Atl bounds
natl <- here("Data", "natl_raster.tif") %>%
  rast()

# Load meta data from AquaX
# TODO: Figure out which species are in the N. Atlantic


# Crop current ------------------------------------------------------------

current <- here(INDIR, paste0("global_full_stacked_", DOMAIN, "_", MODEL, "_ssp126_current.tif")) %>% # load current
  rast() %>%
  crop(., natl, mask = TRUE) # crop to just N.Atl

current_sr <- current %>%
  subset("meta", negate = TRUE) %>%
  app(., "sum", na.rm = TRUE)
names(current_sr) <- "species_richness"

writeRaster(current_sr, filename = here(OUTDIR, "current_richness_natl.tif"), overwrite = TRUE) # save file

# List species within N.Atl -----------------------------------------------

# Get the SppIDs of species with at least one cell of presence within the N.Atl
current_aphias <- current %>%
  subset("meta", negate = TRUE) %>%
  as_tibble() %>%
  summarize(across(everything(), \(x) sum(x, na.rm = TRUE))) %>%
  pivot_longer(cols = everything(),
               names_to = "AphiaID",
               values_to = "present_cells") %>%
  filter(present_cells > 0) %>%
  pull(AphiaID)

current_bd <- current %>%
  subset(current_aphias)

writeRaster(current_bd, filename = here(OUTDIR, "current_biodiversity_full_stack_natl.tif"), overwrite = TRUE)


# Near-future -------------------------------------------------------------

pnear_future <- function(x) {

  nf <- here(INDIR, paste0("global_full_stacked_", DOMAIN, "_", MODEL, "_", x, "_near-future.tif")) %>%  # load raster
    rast() %>%
    crop(., natl, mask = TRUE) %>% # crop to just N.Atl
    subset(current_aphias) # take only the species that are currently present in the N.Atl

  writeRaster(nf, filename = here(OUTDIR, paste0("future_near-future_biodiversity_full_stack_natl_", x, ".tif")), overwrite = TRUE) # save file

  # calculate species richness
  nf_sr <- nf %>%
    app(., "sum", na.rm = TRUE)

  writeRaster(nf_sr, filename = here(OUTDIR, paste0("future_near-future_richness_natl_", x, ".tif")), overwrite = TRUE)

}

walk(SCENARIO_LIST, pnear_future)


# Mid-century -------------------------------------------------------------

pmid_century <- function(x) {

  mc <- here(INDIR, paste0("global_full_stacked_", DOMAIN, "_", MODEL, "_", x, "_mid-future.tif")) %>%  # load raster
    rast() %>%
    crop(., natl, mask = TRUE) %>% # crop to just N.Atl
    subset(current_aphias) # take only the species that are currently present in the N.Atl

  writeRaster(mc, filename = here(OUTDIR, paste0("future_mid-future_biodiversity_full_stack_natl_", x, ".tif")), overwrite = TRUE) # save file

  # calculate species richness
  mc_sr <- mc %>%
    app(., "sum", na.rm = TRUE)

  writeRaster(mc_sr, filename = here(OUTDIR, paste0("future_mid-future_richness_natl_", x, ".tif")), overwrite = TRUE)

}

walk(SCENARIO_LIST, pmid_century)


# End of the century ------------------------------------------------------

pend_century <- function(x) {

  eoc <- here(INDIR, paste0("global_full_stacked_", DOMAIN, "_", MODEL, "_", x, "_far-future.tif")) %>%  # load raster
    rast() %>%
    crop(., natl, mask = TRUE) %>% # crop to just N.Atl
    subset(current_aphias) # take only the species that are currently present in the N.Atl

  writeRaster(eoc, filename = here(OUTDIR, paste0("future_far-future_biodiversity_full_stack_natl_", x, ".tif")), overwrite = TRUE) # save file

  # calculate species richness
  eoc_sr <- eoc %>%
    app(., "sum", na.rm = TRUE)

  writeRaster(eoc_sr, filename = here(OUTDIR, paste0("future_far-future_richness_natl_", x, ".tif")), overwrite = TRUE)

}

walk(SCENARIO_LIST, pend_century)
