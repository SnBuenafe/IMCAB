# DESCRIPTION: Plotting climate layers areas in Shiny App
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

shinyPlot_climate_layers <- function(climate_data, climate_layer, domain) {

  ggList <- list(
    new_scale_fill(),
    new_scale_color(),
    geom_spatraster(data = climate_data, aes(fill = climate), alpha = 0.7)
  )

  # Set colors
  if(climate_layer == "o2os") {
    pal <- rev(brewer.pal(9, "PuBu"))
  } else if(climate_layer == "phos") {
    pal <- rev(brewer.pal(9, "RdPu"))
  } else if(climate_layer == "intpp") {
    pal <- rev(brewer.pal(9, "GnBu"))
  } else if(climate_layer == "mhw") {
    pal <- brewer.pal(9, "Reds")
  } else {
    pal <- rev(brewer.pal(9, "RdYlBu")) # tos, tob
  }

  ggList <- list(ggList,
  scale_fill_continuous(name = "Climate layer",
                        palette = pal,
                        na.value = "transparent",
                        guide = guide_legend(order = 1),
                        aesthetics = c("fill")))

}