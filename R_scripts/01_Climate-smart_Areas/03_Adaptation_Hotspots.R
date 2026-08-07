# DESCRIPTION: Identify climate adaptation hotspots using combined CW and MHW, and the feature approach
# Written by: Kris Jypson Esturas (k.esturas@uq.edu.au)
# Last modified: 06/08/2026

# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
library(tidyterra)
library(here)
library(terra)

# Define directories
INDIR <- here("Data", "Processed", "Ensemble")
MIDDIR <- here("Data", "Processed", "Hotspot Metric")
OUTDIR <- here("Data", "Climate-smart_Areas")

# Load helper functions
source(here("R_scripts", "01_Climate-smart_Areas", "fFeature_CSapproach.R"))

# Load N. Atl raster
natl <- here("Data", "natl_raster.tif") %>%
  rast()

# Define parameters
PERCENTILE <- 30 # using a 30th percentile threshold akin to 30x30 targets
SCENARIO_LIST <- c("ssp126", "ssp245", "ssp370", "ssp585")

# Helper: rescale raster to 0-1
frescale01 <- function(r) {
  r_min <- global(r, "min", na.rm = TRUE) [,1]
  r_max <- global(r, "max", na.rm = TRUE) [,1]
  (r - r_min) / (r_max - r_min)
}

# Adaptation Hotspots (AH): Compute combined metric -----------------------------

# Calculating an AH metric based on high warming and low MHW exposure, using the geometric mean

# looping across scenarios
combined_metric_AH <- function(x){
  # Load rate of warming layer
  tos <- here(INDIR, paste0("tos_ensemble_", x, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("slpTrends") # subset raster; slope of trend = rate of warming

  # Load MHW layer
  mhw <- here(INDIR, paste0("tos_ensemble_", x, "_sum_mhw_intensity.tif")) %>%
    rast()

  # Rescale both layers 0-1; the higher the value for tos the more climate-smart; the lower the value for mhw, the more climate-smart
  tos_scaled <- frescale01(tos)
  mhw_scaled <- frescale01(-mhw)

  # Calculate combined metric (geometric mean)
  combined <- (tos_scaled * mhw_scaled)^(1/2)

  writeRaster(combined, filename = here(MIDDIR, paste0("hotspot_metric_", x, ".tif")), overwrite = TRUE) # save raster
}
walk(SCENARIO_LIST, combined_metric_AH) # loop across scenarios


# Climate Adaptation Hotspots: Global thresholds ---------------------------

# Defining AH as areas of high combined metric: top 30th percentile

# looping across scenarios
padaptation_hotspots_global <- function(x) {

  # Load metric
  metric <- here(MIDDIR, paste0("hotspot_metric_", x, ".tif")) %>%
    rast()

  ah <- fFeature_CSapproach(100 - PERCENTILE, # 70th percentile cutoff -> keeps top 30%
                            metric,
                            direction = 1 # high values = climate-smart
                            )
  writeRaster(ah, filename = here("Data", "Climate-smart_Areas", paste0("climate_adaptation_hotspots_global_", x, ".tif")), overwrite = TRUE) # save raster

}

walk(SCENARIO_LIST, padaptation_hotspots_global) # loop across scenarios


# Climate Adaptation Hotspots: N.Atl thresholds ---------------------------

# Defining AH as areas of high combined metric: top 30th percentile

# looping across scenarios
padaptation_hotspots_natl <- function(x) {

  # Load metric
  metric <- here(MIDDIR, paste0("hotspot_metric_", x, ".tif")) %>%
    rast() %>%
    crop(., natl, mask = TRUE) # cropping to just the north atlantic

  ah <- fFeature_CSapproach(100 - PERCENTILE, # 70th percentile cutoff -> keeps top 30%
                            metric,
                            direction = 1 # high values = climate-smart
  )

  writeRaster(ah, filename = here("Data", "Climate-smart_Areas", paste0("climate_adaptation_hotspots_natl_", x, ".tif")), overwrite = TRUE) # save raster
}

walk(SCENARIO_LIST, padaptation_hotspots_natl) # loop across scenarios


# Plot to visualise: Global -------------------------------------------------

ah_global_all <- SCENARIO_LIST %>%

   map(~ rast(here(OUTDIR, paste0("climate_adaptation_hotspots_global_", .x, ".tif"))) %>%
        subset("climate_layer")) %>%
  rast()

names(ah_global_all) <- SCENARIO_LIST # label each panel by scenario
ah_global_all_f <- as.factor(ah_global_all)

p_global <- ggplot() +
  geom_spatraster(data = ah_global_all_f) +
  facet_wrap(~lyr) +
  scale_fill_manual(values = c("grey85", "firebrick"), na.value = NA,
                    labels = c("Not hotspot", "Hotspot")) +
  labs(title = "Climate Adaptation Hotspots (Global)", fill = "Hotspot") +
  theme_minimal()

ggsave(here(OUTDIR, "climate_adaptation_hotspots_global.png"), p_global, width = 10, height = 8, dpi = 300)


# Plot to visualise: N.Atl ---------------------------------------------------

ah_natl_all <- SCENARIO_LIST %>%

  map(~ rast(here(OUTDIR, paste0("climate_adaptation_hotspots_natl_", .x, ".tif"))) %>%
        subset("climate_layer")) %>%
  rast()

names(ah_natl_all) <- SCENARIO_LIST # label each panel by scenario
ah_natl_all_f <- as.factor(ah_natl_all)

p_natl <- ggplot() +
  geom_spatraster(data = ah_natl_all_f) +
  facet_wrap(~lyr) +
  scale_fill_manual(values = c("grey85", "firebrick"), na.value = NA,
                    labels = c("Not hotspot", "Hotspot")) +
  labs(title = "Climate Adaptation Hotspots (N. Atlantic)", fill = "Hotspot") +
  theme_minimal()

ggsave(here(OUTDIR, "climate_adaptation_hotspots_natl.png"), p_natl, width = 10, height = 8, dpi = 300)
