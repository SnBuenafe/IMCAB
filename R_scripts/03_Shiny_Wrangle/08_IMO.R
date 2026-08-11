# DESCRIPTION: Clean up PSSAs
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 11/08/2026

# Preliminaries -----------------------------------------------------------

# load packages
library(tidyverse)
library(here)
library(terra)
library(tidyterra)
library(rnaturalearth)
library(arcgislayers)

# Define directories
OUTDIR <- here("Data", "Shiny_Data")

# load natl raster & making a bigger buffer
natl <- rast(here("Data", "natl_raster.tif")) %>%
  as.polygons() %>%
  st_as_sf() %>%
  st_buffer(20)

# Loading land just for plotting
land <- ne_countries(scale = "large", type = "countries")


# Particularly Sensitive Sea Areas ----------------------------------------

pssa <- arc_read("https://data-gis.unep-wcmc.org/server/rest/services/Oceanplus/IMO_Global_Distribution_of_Particularly_Sensitive_Sea_Areas__PSSA_/FeatureServer/2") %>%
  vect() %>%
  project(., crs(natl)) %>%
  crop(., natl) %>%
  rename(CATEGORY = pssa) %>%
  subset("CATEGORY")

writeVector(pssa, filename = here(OUTDIR, "pssa.gpkg"), overwrite = TRUE) # save file

ggplot() +
  geom_sf(data = pssa, aes(fill = pssa)) +
  geom_sf(data = land, color = "black", fill = "grey64")
