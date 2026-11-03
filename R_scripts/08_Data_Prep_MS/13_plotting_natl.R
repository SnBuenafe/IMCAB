# DESCRIPTION: Plot pan NW Atlantic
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
LAYER_DIR <- here("Data", "Climate-smart_Areas")
FIG_DIR <- here("Figures")

# Load land
land <- here("Data", "global_land.rds") %>%  # this was made using RNaturalEarth but am loading it now to make things faster
  read_rds()

# Load natl raster
natl <- here("Data", "natl_raster.tif") %>%
  rast()

# Add EEZ
eez <- here("Data", "Raw", "World_EEZ_v12_20231025", "eez_boundaries_v12.shp") %>%
  st_read()

# Plot across time frames -------------------------------------------------

TIMEFRAMES <- c("near-future", "far-future")

pplot <- function(TIMEFRAME) {

  # Make refugia frequency --------------------------------------------------

  # BOTTOM TEMPERATURE
  VARIABLE <- "tob"

  ESM_files <- list.files(LAYER_DIR) %>%
    keep(., \(x) str_detect(x, pattern = VARIABLE) & str_detect(x, pattern = TIMEFRAME) & str_detect(x, pattern = "ESM") & !str_detect(x, pattern ="selection_frequency"))

  pload_ESM <- function(ESM_file) {

    # load raster
    r <- here(LAYER_DIR, ESM_file) %>%
      rast() %>%
      subset("climate_layer") # just taking the climate layer

    return(r)

  }

  ESM_full <- map(ESM_files, pload_ESM) %>%
    reduce(c)

  ESM_freq <- ESM_full %>%
    app(., "sum", na.rm = TRUE) %>%
    mutate(sum = ifelse(sum == 0, yes = NA, no = sum)) # convert 0s to NA

  # Convert to polygons
  ESM_poly_b <- as.polygons(ESM_freq, na.rm = TRUE)
  names(ESM_poly_b) <- "bottom"

  # Save this for future plotting
  writeRaster(ESM_freq, filename = here(LAYER_DIR, paste0("climate_refugia_ESM_selection_frequency_", VARIABLE, "_", TIMEFRAME, ".tif")), overwrite = TRUE)

  # SURFACE TEMPERATURE
  VARIABLE <- "tos"

  ESM_files <- list.files(LAYER_DIR) %>%
    keep(., \(x) str_detect(x, pattern = VARIABLE) & str_detect(x, pattern = TIMEFRAME) & str_detect(x, pattern = "ESM") & !str_detect(x, pattern ="selection_frequency"))

  ESM_full <- map(ESM_files, pload_ESM) %>%
    reduce(c)

  ESM_freq <- ESM_full %>%
    app(., "sum", na.rm = TRUE) %>%
    mutate(sum = ifelse(sum == 0, yes = NA, no = sum)) # convert 0s to NA

  # Convert to polygons
  ESM_poly_s <- as.polygons(ESM_freq, na.rm = TRUE)
  names(ESM_poly_s) <- "surface"

  # Save this for future plotting
  writeRaster(ESM_freq, filename = here(LAYER_DIR, paste0("climate_refugia_ESM_selection_frequency_", VARIABLE, "_", TIMEFRAME, ".tif")), overwrite = TRUE)

  # Plot refugia ------------------------------------------------------------

  # Plotting bottom and surface together
  gg <- ggplot() +
    geom_sf(data = ESM_poly_b, aes(fill = as.factor(bottom), color = as.factor(bottom)), alpha = 0.8) +
    scale_fill_manual(name = "Bottom",
                      aesthetics = c("fill", "color"),
                      values = c(`1` = "#DDE9EC",
                                 `2` = "#88CADD",
                                 `3` = "#0092C2",
                                 `4` = "#144A90")) +
    new_scale_fill() +
    new_scale_color() +
    geom_sf(data = ESM_poly_s, aes(fill = as.factor(surface), color = as.factor(surface)), alpha = 0.8) +
    scale_fill_manual(name = "Surface",
                      aesthetics = c("fill", "color"),
                      values = c(`1` = "#fee391",
                                 `2` = "#fec44f",
                                 `3` = "#fe9929",
                                 `4` = "#ec7014")) +
    geom_sf(data = eez, fill = NA, color = "grey30", linetype = "dashed", linewidth = 1) +
    geom_sf(data = land, fill = "grey64", color = "black") +
    coord_sf(xlim = st_bbox(natl)$xlim, ylim = st_bbox(natl)$ylim) +
    theme_bw() +
    theme(panel.border = element_rect(color = "black", linewidth = 1),
          axis.ticks = element_line(color = "black", linewidth = 0.5),
          axis.ticks.length = unit(0.1, "cm"))

  ggsave(plot = gg, filename = here(FIG_DIR, paste0("ESM_refugia_both_", TIMEFRAME, ".png")), width = 15, height = 10, dpi = 600) # save file

  # Plotting bottom
  gg_b <- ggplot() +
    geom_sf(data = ESM_poly_b, aes(fill = as.factor(bottom), color = as.factor(bottom))) +
    scale_fill_manual(name = "Bottom",
                      aesthetics = c("fill", "color"),
                      values = c(`1` = "#DDE9EC",
                                 `2` = "#88CADD",
                                 `3` = "#0092C2",
                                 `4` = "#144A90")) +
    geom_sf(data = eez, fill = NA, color = "grey30", linetype = "dashed", linewidth = 1) +
    geom_sf(data = land, fill = "grey64", color = "black") +
    coord_sf(xlim = st_bbox(natl)$xlim, ylim = st_bbox(natl)$ylim) +
    theme_bw() +
    theme(panel.border = element_rect(color = "black", linewidth = 1),
          axis.ticks = element_line(color = "black", linewidth = 0.5),
          axis.ticks.length = unit(0.1, "cm"))

  ggsave(plot = gg_b, filename = here(FIG_DIR, paste0("ESM_refugia_bottom_", TIMEFRAME, ".png")), width = 15, height = 10, dpi = 600) # save file

  # Plotting surface
  gg_s <- ggplot() +
    geom_sf(data = ESM_poly_s, aes(fill = as.factor(surface), color = as.factor(surface))) +
    scale_fill_manual(name = "Surface",
                      aesthetics = c("fill", "color"),
                      values = c(`1` = "#fee391",
                                 `2` = "#fec44f",
                                 `3` = "#fe9929",
                                 `4` = "#ec7014")) +
    geom_sf(data = eez, fill = NA, color = "grey30", linetype = "dashed", linewidth = 1) +
    geom_sf(data = land, fill = "grey64", color = "black") +
    coord_sf(xlim = st_bbox(natl)$xlim, ylim = st_bbox(natl)$ylim) +
    theme_bw() +
    theme(panel.border = element_rect(color = "black", linewidth = 1),
          axis.ticks = element_line(color = "black", linewidth = 0.5),
          axis.ticks.length = unit(0.1, "cm"))

  ggsave(plot = gg_s, filename = here(FIG_DIR, paste0("ESM_refugia_surface_", TIMEFRAME, ".png")), width = 15, height = 10, dpi = 600) # save file


}

walk(TIMEFRAMES, pplot)
