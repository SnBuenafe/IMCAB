# DESCRIPTION: Loading and plotting sectoral areas/ISA areas in Shiny App
# Written by: Tin Buenafe
# Last modified: 02/11/2026


# Preliminaries ----------------------------------------------------------

# Load package
library(here)
library(tidyverse)
library(ggnewscale)
library(terra)


# Function ---------------------------------------------------------------

shinyLoad_sectoral_areas <- function(sectoral_areas) {

  # empty list
  ggList <- list()

  if("nafo_closures" %in% sectoral_areas) {
    closures <- here("Data", "Shiny_Data", "nafo_closures.gpkg") %>% 
      vect()

    ggList <- list(ggList,
      new_scale_fill(),
      new_scale_color(),
      geom_sf(data = closures, aes(fill = CATEGORY, color = CATEGORY), alpha = 0.7, size = 0.5),
      scale_fill_manual(name = "NAFO VMEs",
                    values = c("VMEs" = "#8C3048",
                                "Seamount Closures" = "#091026"),
                    aesthetics = c("color", "fill"),
                    guide = guide_legend(order = 12))
      )
  }

  if("neafc_closures" %in% sectoral_areas) {
    closures <- here("Data", "Shiny_Data", "neafc_closures.gpkg") %>% 
      vect()

    ggList <- list(ggList,
      new_scale_fill(),
      new_scale_color(),
      geom_sf(data = closures, aes(fill = CATEGORY, color = CATEGORY), alpha = 0.7, size = 0.5),
      scale_fill_manual(name = "NEAFC VMEs",
              values = c("Altair Seamounts" = "#65695B",
                          "Antialtair Seamounts" = "#9CA38E",
                          "Mid Atlantic Ridge" = "#8A9EAB",
                          "Hatton-Rockall Closures" = "#4C6170"
                          ),
              aesthetics = c("color", "fill"),
              guide = guide_legend(order = 13))
      )

  }

  if("isa" %in% sectoral_areas) {
    isa <- here("Data", "Shiny_Data", "isa_exploration.gpkg") %>% 
      vect()

    ggList <- list(ggList,
      new_scale_fill(),
      new_scale_color(),
      geom_sf(data = isa, aes(fill = CATEGORY, color = CATEGORY), alpha = 0.7, size = 0.5),
      scale_fill_manual(name = "ISA Exploration Areas",
              values = c("Polymetallic Sulphides" = "#5E1742"),
              guide = guide_legend(order = 16),
              aesthetics = c("color", "fill")))
  }

  return(ggList)

}