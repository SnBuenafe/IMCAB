# DESCRIPTION: Plot refugia within extent of ACM
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 16/09/2026

# Preliminaries -----------------------------------------------------------

# Load packages
library(here)
library(tidyverse)
library(terra)
library(sf)
library(tidyterra)
library(ggnewscale)

# Directories
LAYER_DIR <- here("Data", "NATL_Layers")
FIG_DIR <- here("Figures")

# Load land
land <- here("Data", "global_land.rds") %>%  # this was made using RNaturalEarth but am loading it now to make things faster
  read_rds()

# Load natl raster
natl <- here("Data", "natl_raster.tif") %>%
  rast()

# Load EEZ
eez <- here("Data", "Raw", "World_EEZ_v12_20231025", "eez_boundaries_v12.shp") %>%
  st_read()

# Load one ACM to get the extent
ACM_box <- here("Data", "ACM", "Raw_Metrics", "ACM_temp_bottom_monmean_far-future_temporal_trend.tif") %>%
  rast() %>%
  trim() %>%
  mutate(cat = ifelse(!is.na(slpTrends), yes = 1, no = NA)) %>%
  subset("cat") %>%
  as.polygons(aggregate = TRUE)
# plot(ACM_box)

ACM_ext <- ACM_box %>%
  ext()

# Plot across time frames -------------------------------------------------

TIMEFRAMES <- c("near-future", "far-future")


# Do the bottom -----------------------------------------------------------

pplot_bottom <- function(TIMEFRAME) {

  # BOTTOM TEMPERATURE
  VARIABLE <- "tob"

  # Load selection frequency from ESM
  ESM <- here(LAYER_DIR, paste0("climate_refugia_ESM_selection_frequency_", VARIABLE, "_", TIMEFRAME, ".tif")) %>%
    rast() %>%
    mutate(bottom = ifelse(sum >= 1, yes = 1, no = NA)) %>%
    subset("bottom")

  ESM <- ESM %>%
    as.polygons(., aggregate = TRUE) %>%
    union()

  ACM <- here(LAYER_DIR, paste0("climate_refugia_ACM_", VARIABLE, "_", TIMEFRAME, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("climate_layer") %>%
    mutate(climate_layer = ifelse(climate_layer == 0, yes = NA, no = climate_layer))

  # Convert to polygons
  ACM_b <- as.polygons(ACM, aggregate = TRUE, na.rm = TRUE)
  names(ACM_b) <- "bottom"

  # Plot refugia (bottom)------------------------------------------------------------
  gg <- ggplot() +
    geom_sf(data = ESM, fill = "#3C678E", color = "#3C678E", alpha = 0.8) +
    geom_sf(data = ACM_b, fill = "#6DADD8", color = "#6DADD8", alpha = 0.8) +
    geom_sf(data = eez, fill = NA, color = "grey30", linetype = "dashed", linewidth = 1) +
    geom_sf(data = land, fill = "grey64", color = "black") +
    geom_sf(data = ACM_box, fill = NA, color = "#3e5366", linewidth = 1) + # outline extent of model outputs
    coord_sf(xlim = st_bbox(natl)$xlim, ylim = st_bbox(natl)$ylim) +
    theme_bw() +
    theme(panel.border = element_rect(color = "black", linewidth = 1),
          axis.ticks = element_line(color = "black", linewidth = 0.5),
          axis.ticks.length = unit(0.1, "cm"))

  ggsave(plot = gg, filename = here(FIG_DIR, paste0("ESM_and_ACM_refugia_bottom_", TIMEFRAME, ".png")), width = 15, height = 10, dpi = 600) # save file

  # Inset
  gg_in <- ggplot() +
    geom_sf(data = ESM, fill = "#3C678E", color = "#3C678E", alpha = 0.8) +
    geom_sf(data = ACM_b, fill = "#6DADD8", color = "#6DADD8", alpha = 0.8) +
    geom_sf(data = eez, fill = NA, color = "grey30", linetype = "dashed", linewidth = 1) +
    geom_sf(data = land, fill = "grey64", color = "black") +
    geom_sf(data = ACM_box, fill = NA, color = "#3e5366", linewidth = 1) + # outline extent of model outputs
    coord_sf(xlim = c(ACM_ext$xmin, ACM_ext$xmax), ylim = c(ACM_ext$ymin, ACM_ext$ymax)) +
    theme_bw() +
    theme(panel.border = element_rect(color = "black", linewidth = 3),
          axis.ticks = element_line(color = "black", linewidth = 1.5),
          axis.ticks.length = unit(0.1, "cm"))

  ggsave(plot = gg_in, filename = here(FIG_DIR, paste0("ESM_and_ACM_refugia_bottom_", TIMEFRAME, "_inset.png")), width = 15, height = 10, dpi = 600) # save file

}

walk(TIMEFRAMES, pplot_bottom)


# Do the surface ----------------------------------------------------------

pplot_surface <- function(TIMEFRAME) {

  # SURFACE TEMPERATURE
  VARIABLE <- "tos"

  # Load selection frequency from ESM
  ESM <- here(LAYER_DIR, paste0("climate_refugia_ESM_selection_frequency_", VARIABLE, "_", TIMEFRAME, ".tif")) %>%
    rast() %>%
    mutate(surface = ifelse(sum >= 1, yes = 1, no = NA)) %>%
    subset("surface")

  ESM <- ESM %>%
    as.polygons(., aggregate = TRUE) %>%
    union()

  ACM <- here(LAYER_DIR, paste0("climate_refugia_ACM_", VARIABLE, "_", TIMEFRAME, "_temporal_trend.tif")) %>%
    rast() %>%
    subset("climate_layer") %>%
    mutate(climate_layer = ifelse(climate_layer == 0, yes = NA, no = climate_layer))

  # Convert to polygons
  ACM_s <- as.polygons(ACM, aggregate = TRUE, na.rm = TRUE)
  names(ACM_s) <- "surface"

  # Plot refugia (surface)------------------------------------------------------------
  gg <- ggplot() +
    geom_sf(data = ESM, fill = "#ec7014", color = "#ec7014", alpha = 0.8) +
    geom_sf(data = ACM_s, fill = "#fec44f", color = "#fec44f", alpha = 0.8) +
    geom_sf(data = eez, fill = NA, color = "grey30", linetype = "dashed", linewidth = 1) +
    geom_sf(data = land, fill = "grey64", color = "black") +
    geom_sf(data = ACM_box, fill = NA, color = "#c76128", linewidth = 1) + # outline extent of model outputs
    coord_sf(xlim = st_bbox(natl)$xlim, ylim = st_bbox(natl)$ylim) +
    theme_bw() +
    theme(panel.border = element_rect(color = "black", linewidth = 1),
          axis.ticks = element_line(color = "black", linewidth = 0.5),
          axis.ticks.length = unit(0.1, "cm"))

  ggsave(plot = gg, filename = here(FIG_DIR, paste0("ESM_and_ACM_refugia_surface_", TIMEFRAME, ".png")), width = 15, height = 10, dpi = 600) # save file

  # Inset
  gg_in <- ggplot() +
    geom_sf(data = ESM, fill = "#ec7014", color = "#ec7014", alpha = 0.8) +
    geom_sf(data = ACM_s, fill = "#fec44f", color = "#fec44f", alpha = 0.8) +
    geom_sf(data = eez, fill = NA, color = "grey30", linetype = "dashed", linewidth = 1) +
    geom_sf(data = land, fill = "grey64", color = "black") +
    geom_sf(data = ACM_box, fill = NA, color = "#c76128", linewidth = 1) + # outline extent of model outputs
    coord_sf(xlim = c(ACM_ext$xmin, ACM_ext$xmax), ylim = c(ACM_ext$ymin, ACM_ext$ymax)) +
    theme_bw() +
    theme(panel.border = element_rect(color = "black", linewidth = 3),
          axis.ticks = element_line(color = "black", linewidth = 1.5),
          axis.ticks.length = unit(0.1, "cm"))

  ggsave(plot = gg_in, filename = here(FIG_DIR, paste0("ESM_and_ACM_refugia_surface_", TIMEFRAME, "_inset.png")), width = 15, height = 10, dpi = 600) # save file

}

walk(TIMEFRAMES, pplot_surface)
