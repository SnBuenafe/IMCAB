# DESCRIPTION: Plotting climate-smart areas in Shiny App
# Written by: Tin Buenafe
# Last modified: 02/11/2026


# Preliminaries ----------------------------------------------------------

# Load packages
library(terra)
library(ggnewscale)
library(tidyverse)
library(tidyterra)
library(sf)

# Function ---------------------------------------------------------------

shinyPlot_climate_smart_areas <- function(input, climate_smart_areas) {

  ggList <- list()

  if("climate_refugia" %in% input) {

  refugia <- climate_smart_areas %>%
    terra::subset("climate_refugia") %>%
    tidyterra::mutate(climate_refugia = ifelse(climate_refugia == 1, yes = "Climate Refugia", no = NA)) %>%
    as.polygons(aggregate = TRUE, na.rm = TRUE)

  ggList <- list(ggList,
    new_scale_fill(),
    new_scale_color(),
    geom_sf(data = refugia, aes(fill = climate_refugia, color = climate_refugia), na.rm = TRUE, alpha = 0.7),
    scale_fill_manual(name = "",
                  values = c("Climate Refugia" = "#405f73"),
                  aesthetics = c("fill", "color"),
                  guide = guide_legend(order = 5),
                  na.value = NA)
  )

  }

  if("adaptation_hotspots" %in% input) {

    adaptation <- climate_smart_areas %>%
      terra::subset("adaptation_hotspots") %>%
      tidyterra::mutate(adaptation_hotspots = ifelse(adaptation_hotspots == 1, yes = "Adaptation Hotspots", no = NA)) %>%
      as.polygons(aggregate = TRUE, na.rm = TRUE)

    ggList <- list(ggList,
      new_scale_fill(),
      new_scale_color(),
      geom_sf(data = adaptation, aes(fill = adaptation_hotspots, color = adaptation_hotspots), na.rm = TRUE, alpha = 0.7),
      scale_fill_manual(name = "Adaptation Hotspots",
                  values = c("Adaptation Hotspots" = "#405952"),
                  aesthetics = c("fill", "color"),
                  guide = guide_legend(order = 5),
                  na.value = NA)
    )

  }

  return(ggList)

    }