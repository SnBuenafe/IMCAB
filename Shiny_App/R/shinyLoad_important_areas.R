# DESCRIPTION: Loading and plotting 'Important Areas' in Shiny App
# Written by: Tin Buenafe
# Last modified: 02/11/2026


# Preliminaries ----------------------------------------------------------

# Load package
library(here)
library(tidyverse)
library(ggnewscale)
library(terra)


# Function ---------------------------------------------------------------

shinyLoad_important_areas <- function(important_areas) {

  ggList <- list()

  # IMMA
  if("imma_migratory" %in% important_areas) {
    imma <- here("Data", "Shiny_Data", "imma_migratory_natl.gpkg") %>% 
      vect()

    ggList <- list(ggList,
      new_scale_color(),
      new_scale_fill(),
      geom_sf(data = imma, aes(fill = "IMMA (migratory)", color = "IMMA (migratory)"), size = 1, alpha = 0.7),
      scale_fill_manual(name = "",
                  values = "#88A8B5",
                  guide = guide_legend(order = 6),
                  aesthetics = c("fill", "color")))
  }

  if("imma_non-migratory" %in% important_areas) {
    imma <- here("Data", "Shiny_Data", "imma_non-migratory_natl.gpkg") %>%
        vect()
    
    ggList <- list(ggList,
      new_scale_color(),
      new_scale_fill(),
      geom_sf(data = imma, aes(fill = "IMMA (non-migratory)", color = "IMMA (non-migratory)"), size = 1, alpha = 0.7),
      scale_fill_manual(name = "",
                        values = "#a3c9d9",
                        guide = guide_legend(order = 7),
                        aesthetics = c("fill", "color")))
  }

  if("isra_migratory" %in% important_areas) {
    isra <- here("Data", "Shiny_Data", "isra_migratory_natl.gpkg") %>%
      vect()

    ggList <- list(ggList,
      new_scale_color(),
      new_scale_fill(),
      geom_sf(data = isra, aes(fill = "ISRA (migratory)", color = "ISRA (migratory)"),
                size = 1, alpha = 0.7),
      scale_fill_manual(name = "",
                          values = "#E39639",
                          guide = guide_legend(order = 8),
                          aesthetics = c("fill", "color")))
  }

  if("isra_non-migratory" %in% important_areas) {
    isra <- here("Data", "Shiny_Data", "isra_non-migratory_natl.gpkg") %>%
      vect()

    ggList <- list(ggList,
      new_scale_color(),
      new_scale_fill(),
      geom_sf(data = isra, aes(fill = "ISRA (non-migratory)", color = "ISRA (non-migratory)"), size = 1, alpha = 0.7),
      scale_fill_manual(name = "",
                        values = "#f2a03d",
                        guide = guide_legend(order = 9),
                        aesthetics = c("fill", "color")))
  }

  if("kba" %in% important_areas) {
    kba <- here("Data", "Shiny_Data", "kba_natl.gpkg") %>%
      vect()

    ggList <- list(ggList,
      new_scale_color(),
      new_scale_fill(),
      geom_sf(data = kba, aes(fill = "KBA", color = "KBA"), size = 1, alpha = 0.7),
      scale_fill_manual(name = "",
                  values = "#d99066",
                  guide = guide_legend(order = 10),
                  aesthetics = c("fill", "color")))
  }

  if("ebsa" %in% important_areas) {
    ebsa <- here("Data", "Shiny_Data", "ebsa_natl.gpkg") %>%
      vect()

    ggList <- list(ggList,
      new_scale_color(),
      new_scale_fill(),
      geom_sf(data = ebsa, aes(fill = "EBSA", color = "EBSA"), size = 1, alpha = 0.7),
      scale_fill_manual(name = "",
                          values = "#517360",
                          guide = guide_legend(order = 11),
                          aesthetics = c("fill", "color"))
    )
  }

  return(ggList)
}

        
        
