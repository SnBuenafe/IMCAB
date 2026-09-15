# DESCRIPTION: Prepare climate-smart areas data
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 05/08/2026


# PRELIMINARIES -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(tidyterra)
library(terra)

# Define directories
INDIR <- here("Data", "Climate-smart_Areas")
OUTDIR <- here("Data", "Shiny_Data")

# Define preliminaries
SCENARIO_LIST <- c("ssp126", "ssp245", "ssp370", "ssp585")

# Load N.Atl
natl <- rast(here("Data", "natl_raster.tif"))

# Climate refugia: GLOBAL THRESHOLDS --------------------------------------

pmake_global <- function(x) {

  g <- rast(here(INDIR, paste0("climate_refugia_global_", x, "_temporal_trend.tif"))) %>%
    subset("climate_layer") %>%
    crop(., natl, mask = TRUE)

  names(g) <- paste0("global_", x)

  return(g)

}

# running loop across scenarios
refugia_global <- map(SCENARIO_LIST, pmake_global) %>%
  reduce(c) %>%
  mutate(across(everything(), ~ifelse(.x == 0, yes = NA, no = .x))) %>%
  mutate(across(everything(), ~as.factor(.x)))

# Climate refugia: N.ATL THRESHOLDS ---------------------------------------

pmake_natl <- function(x) {

  n <- rast(here(INDIR, paste0("climate_refugia_natl_", x, "_temporal_trend.tif"))) %>%
    subset("climate_layer")

  names(n) <- paste0("natl_", x)

  return(n)

}

# running loop across scenarios
refugia_natl <- map(SCENARIO_LIST, pmake_natl) %>%
  reduce(c) %>%
  mutate(across(everything(), ~ifelse(.x == 0, yes = NA, no = .x))) %>%
  mutate(across(everything(), ~as.factor(.x)))

# Combine refugia layers --------------------------------------------------

refugia <- c(refugia_global, refugia_natl)

writeRaster(refugia, filename = here(OUTDIR, "climate_refugia_10.tif"), overwrite = TRUE) # save

# High risk areas: GLOBAL THRESHOLDS --------------------------------------

pmake_global <- function(x) {

  g <- rast(here(INDIR, paste0("climate_risk_global_", x, "_warming.tif"))) %>%
    subset("climate_layer") %>%
    crop(., natl, mask = TRUE)

  names(g) <- paste0("global_", x)

  return(g)

}

# running loop across scenarios
risk_global <- map(SCENARIO_LIST, pmake_global) %>%
  reduce(c) %>%
  mutate(across(everything(), ~ifelse(.x == 0, yes = NA, no = .x))) %>%
  mutate(across(everything(), ~as.factor(.x)))

# High risk areas: N.ATL THRESHOLDS ---------------------------------------

pmake_natl <- function(x) {

  n <- rast(here(INDIR, paste0("climate_risk_natl_", x, "_warming.tif"))) %>%
    subset("climate_layer")

  names(n) <- paste0("natl_", x)

  return(n)

}

# running loop across scenarios
risk_natl <- map(SCENARIO_LIST, pmake_natl) %>%
  reduce(c) %>%
  mutate(across(everything(), ~ifelse(.x == 0, yes = NA, no = .x))) %>%
  mutate(across(everything(), ~as.factor(.x)))


# Combine high risk areas layers -------------------------------------------------

risk <- c(risk_global, risk_natl)

writeRaster(risk, filename = here(OUTDIR, "high_risk_5.tif"), overwrite = TRUE) # save


# Adaptation hotspots: GLOBAL THRESHOLDS ----------------------------------

pmake_global <- function(x) {

  g <- rast(here(INDIR, paste0("climate_adaptation_hotspots_global_", x, ".tif"))) %>%
    subset("climate_layer") %>%
    crop(., natl, mask = TRUE)

  names(g) <- paste0("global_", x)

  return(g)

}

# running loop across scenarioss
adaptation_global <- map(SCENARIO_LIST, pmake_global) %>%
  reduce(c) %>%
  mutate(across(everything(), ~ifelse(.x == 0, yes = NA, no = .x))) %>%
  mutate(across(everything(), ~as.factor(.x)))

# Adaptation hotspots: N.ATL THRESHOLDS ---------------------------------------

pmake_natl <- function(x) {

  n <- rast(here(INDIR, paste0("climate_adaptation_hotspots_natl_", x, ".tif"))) %>%
    subset("climate_layer")

  names(n) <- paste0("natl_", x)

  return(n)

}

# running loop across scenarios
adaptation_natl <- map(SCENARIO_LIST, pmake_natl) %>%
  reduce(c) %>%
  mutate(across(everything(), ~ifelse(.x == 0, yes = NA, no = .x))) %>%
  mutate(across(everything(), ~as.factor(.x)))

# Combine adaptation hotspots layers -------------------------------------------------

adaptation <- c(adaptation_global, adaptation_natl)

writeRaster(adaptation, filename = here(OUTDIR, "adaptation_hotspots.tif"), overwrite = TRUE) # save
