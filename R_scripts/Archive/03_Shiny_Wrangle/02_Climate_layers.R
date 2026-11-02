# DESCRIPTION: Prepare climate layers
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 06/08/2026


# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(tidyterra)
library(terra)

# Define directories
INDIR <- here("Data", "Processed", "Ensemble")
OUTDIR <- here("Data", "Shiny_Data")

# Define preliminaries
SCENARIO_LIST <- c("ssp126", "ssp245", "ssp370", "ssp585")

# Load N.Atl
natl <- rast(here("Data", "natl_raster.tif")) %>%
  as.polygons() %>%
  st_as_sf() %>%
  st_buffer(20)

# Climate warming ---------------------------------------------------------

pwarming <- function(x) {

  rw <- here(INDIR, paste0("tos_ensemble_", x, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("slpTrends") %>%
    crop(., natl, mask = TRUE)

  names(rw) <- paste0("tos_", x)

  return(rw)

}

warming <- map(SCENARIO_LIST, pwarming) %>%
  reduce(c)

# Ocean acidification -----------------------------------------------------

pacidification <- function(x) {

  rw <- here(INDIR, paste0("phos_ensemble_", x, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("slpTrends") %>%
    crop(., natl, mask = TRUE)

  names(rw) <- paste0("phos_", x)

  return(rw)

}

acidification <- map(SCENARIO_LIST, pacidification) %>%
  reduce(c)


# Ocean deoxygenation -----------------------------------------------------

pdeoxygenation <- function(x) {

  rw <- here(INDIR, paste0("o2os_ensemble_", x, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("slpTrends") %>%
    crop(., natl, mask = TRUE)

  names(rw) <- paste0("o2os_", x)

  return(rw)

}

deoxygenation <- map(SCENARIO_LIST, pdeoxygenation) %>%
  reduce(c)


# Primary productivity ----------------------------------------------------

pproductivity <- function(x) {

  rw <- here(INDIR, paste0("intpp_ensemble_", x, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("slpTrends") %>%
    crop(., natl, mask = TRUE)

  names(rw) <- paste0("intpp_", x)

  return(rw)

}

productivity <- map(SCENARIO_LIST, pproductivity) %>%
  reduce(c)


# MHW ---------------------------------------------------------------------

pmhw <- function(x) {

  rw <- here(INDIR, paste0("tos_ensemble_", x, "_sum_mhw_intensity.tif")) %>%
    rast() %>%
    subset("sum") %>%
    crop(., natl, mask = TRUE)

  names(rw) <- paste0("MHW_", x)

  return(rw)

}

mhw <- map(SCENARIO_LIST, pmhw) %>%
  reduce(c)


# Climate velocity --------------------------------------------------------

pvelocity <- function(x) {

  rw <- here(INDIR, paste0("tos_ensemble_", x, "_velocity.tif")) %>%
    rast() %>%
    subset("voccMag") %>%
    crop(., natl, mask = TRUE)

  names(rw) <- paste0("velocity_", x)

  return(rw)

}

velocity <- map(SCENARIO_LIST, pvelocity) %>%
  reduce(c)


# Combine everything into one raster --------------------------------------

climate_layers <- c(warming, acidification, deoxygenation, productivity, mhw, velocity)

writeRaster(climate_layers, filename = here(OUTDIR, "climate_layers.tif"), overwrite = TRUE) # save
