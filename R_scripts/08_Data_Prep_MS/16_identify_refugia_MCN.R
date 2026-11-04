# DESCRIPTION: Identifying refugia in the planning region (Maritimes Conservation Network)
# Written by: Tin Buenafe
# Last modified: 03/11/2026


# Preliminaries ----------------------------------------------------------

# Load packages
library(here)
library(tidyverse)
library(terra)
library(tidyterra)
library(sf)

# Install package from DFO
# https://github.com/dfo-mar-mpas/MarConsNetData
# remotes::install_github("dfo-mar-mpas/MarConsNetData")
library(MarConsNetData)

# Set parameters
TIMEFRAMES <- c("near-future", "far-future")
DOMAINS <- c("tos", "tob")
SCENARIOS <- c("ssp126", "ssp245", "ssp370", "ssp585")
THRESHOLD <- 10

# Set directories
ACM_DIR <- here("Data", "Processed", "Raw_Metrics", "ACM")
ENS_DIR <- here("Data", "Processed", "Ensemble_Median")
MCN_DIR <- here("Data", "MCN_Layers")

# Load function
source(here("R_scripts", "04_Climate-smart_Areas", "fFeature_CSapproach.R"))

# Define region
pr <- data_bioregion() # data_planning_areas() %>% 
  # vect()
plot(pr)


# Identifying refugia: ESMs ---------------------------------------------------------------

fidentify_refugia <- function(TIMEFRAME, DOMAIN, SCENARIO) {

  esm <- here(ENS_DIR, paste0(DOMAIN, "_ensemble_", SCENARIO, "_", TIMEFRAME, "_roc.tif")) %>% 
    rast() %>% 
    subset("MMEnsemble_Median") %>% 
    crop(., pr, mask = TRUE) # crop to planning region

  cr <- fFeature_CSapproach(THRESHOLD, esm, direction = -1) %>% 
    subset("climate_layer")

  names(cr) <- paste0(DOMAIN, "_", SCENARIO, "_", TIMEFRAME)
  return(cr)

}

# All refugia
l <- expand_grid(TIMEFRAME = TIMEFRAMES, DOMAIN = DOMAINS, SCENARIO = SCENARIOS)
cr <- pmap(l, fidentify_refugia) %>% 
  reduce(c)
writeRaster(cr, filename = here(MCN_DIR, "climate_refugia_ESMs.tif"), filetype = "GTiff", overwrite = TRUE) # save climate refugia

# Create selection frequency per TIMEFRAME-DOMAIN combination ------------

fselection_frequency <- function(TIMEFRAME, DOMAIN) {

  subs_names <- names(cr) %>% 
    keep(., \(x) str_detect(x, pattern = DOMAIN) & str_detect(x, pattern = TIMEFRAME))

  cr_subset <- cr %>%
    subset(subs_names)
    
  cr_subset <- app(cr_subset, "sum", na.rm = TRUE) %>% 
    mutate(!!sym(paste0(TIMEFRAME, "_", DOMAIN)) := ifelse(sum > 0, yes = 1, no = 0)) %>% 
    subset("sum", negate = TRUE)

  return(cr_subset)
    
}

l <- expand_grid(TIMEFRAME = TIMEFRAMES, DOMAIN = DOMAINS)
cr_selfreq <- pmap(l, fselection_frequency) %>% 
  reduce(c)
plot(cr_selfreq)
writeRaster(cr_selfreq, filename = here(MCN_DIR, "climate_refugia_ESMs_selection_frequency.tif"), filetype = "GTiff", overwrite = TRUE)  # save file


# Identifying refugia: ACMs ----------------------------------------------

fidentify_refugia <- function(TIMEFRAME, DOMAIN) {

  if(DOMAIN == "tos") {
    dmn <- "surface"
  } else if(DOMAIN == "tob") {
    dmn <- "bottom"
  } else {
    cat("Wrong domain!\n")
  }

  # Load file
  ref <- here(ACM_DIR, paste0("ACM_temp_", dmn, "_monmean_", TIMEFRAME, "_temporal_trend.tif")) %>% 
    rast() %>% 
    crop(., pr, mask = TRUE) %>% 
    subset("slpTrends")

  # Identify refugia
  cr <- fFeature_CSapproach(THRESHOLD, ref, direction = -1) %>% # low values = climate-smart
    subset("climate_layer")

  names(cr) <- paste0(TIMEFRAME, "_", DOMAIN)
  return(cr)

}

l <- expand_grid(TIMEFRAME = TIMEFRAMES, DOMAIN = DOMAINS)
cr_acm <- pmap(l, fidentify_refugia) %>% 
  reduce(c)
writeRaster(cr_acm, filename = here(MCN_DIR, "climate_refugia_ACMs.tif"), filetype = "GTiff", overwrite = TRUE)


# Identify no-regret refugia ---------------------------------------------

# 'No-regret' refugia are identified in both ESMs and ACM as climate refugia

fidentify_noregret <- function(TIMEFRAME, DOMAIN) {

  # Subset climate refugia (ACM)
  subs_acm <- cr_acm %>% 
    subset(paste0(TIMEFRAME, "_", DOMAIN))

  # Subset climate refugia (ESMs)
  subs_esm <- cr_selfreq %>% 
    subset(paste0(TIMEFRAME, "_", DOMAIN)) %>% 
    resample(., subs_acm, method = "near")# `near` method since we're doing categorical resampling

  # Combine the two
  comb_subs <- c(subs_acm, subs_esm)
  names(comb_subs) <- c(paste0("ACM_", TIMEFRAME, "_", DOMAIN), paste0("ESM_", TIMEFRAME, "_", DOMAIN))

  return(comb_subs)

}

l <- expand_grid(TIMEFRAME = TIMEFRAMES, DOMAIN = DOMAINS)
noregret_cr <- pmap(l, fidentify_noregret) %>% 
  reduce(c)
writeRaster(noregret_cr, filename = here(MCN_DIR, paste0("climate_refugia_noregret.tif")), overwrite = TRUE, filetype = "GTiff")

# Notes: 
# 1. no overlap in near-future, surface
# 2. some overlap in near-future, bottom
# 3. some overlap in far-future, surface
# 4. some overlap in far-future, bottom

# So let's use far-future stuff for subsequent analyses