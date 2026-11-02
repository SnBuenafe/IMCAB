# DESCRIPTION: Loading climate-smart areas in Shiny App
# Written by: Tin Buenafe
# Last modified: 02/11/2026


# Preliminaries ----------------------------------------------------------

# Load packages
library(here)
library(terra)
library(tidyverse)

# Function ---------------------------------------------------------------

shinyLoad_climate_smart_areas <- function(climate_smart_areas, data, domain, timeperiod, scenario_refugia, scenario_hotspots) {

  # Default values
  refugia <- NULL
  hotspots <- NULL
  if(timeperiod == "none") { timeperiod = "" }

      if("climate_refugia" %in% climate_smart_areas) {

        # load climate refugia raster
        if(data == "ACM") {
          refugia <- here("Data", "Climate-smart_Areas", paste0("climate_refugia_", data, "_", domain, "_", timeperiod, ".tif")) %>% 
            rast() %>% 
            subset("climate_layer") %>% 
            extend(., natl)
        } else if(data == "ESM") {
          refugia <- here("Data", "Climate-smart_Areas", paste0("climate_refugia_", "ESM", "_", "tos", "_", "ssp245", "_", "far-future", ".tif")) %>% 
            rast() %>% 
            subset("climate_layer")
        }

        names(refugia) <- "climate_refugia"

      }

      if("adaptation_hotspots" %in% climate_smart_areas) {

        # load adaptation hotspots raster
        hotspots <- here("Data", "Climate-smart_Areas", paste0("climate_adaptation_hotspots_natl_", scenario_hotspots, ".tif")) %>%
          rast() %>% 
          subset("climate_layer") %>% 
          crop(., natl, mask = TRUE)

        names(hotspots) <- "adaptation_hotspots"

      }

  # combine all layers into one output
  out <- c(names(refugia), names(hotspots))

  climate_smart_areas <- list(refugia, hotspots) %>%
    # discard(is.null) %>%
    reduce(c)

  names(climate_smart_areas) <- out # make sure to retain names

  return(climate_smart_areas)

}