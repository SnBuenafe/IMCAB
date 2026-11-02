# DESCRIPTION: Cropping MPAs to N.Atl
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 01/11/2026

# PRELIMINARIES -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(tidyterra)
library(sf)
library(terra)

# Define directories
INDIR <- here("Data", "Raw")
OUTDIR <- here("Data", "Shiny_Data")

# load natl raster & making a bigger buffer
natl <- rast(here("Data", "natl_raster.tif")) %>%
  as.polygons() %>%
  st_as_sf() %>%
  st_buffer(20)

# MPAs --------------------------------------------------------------------

# Load MPAs and crop each to the N.Atl extent
mpa1 <- here(INDIR, "WDPA_WDOECM_Aug2026_Public_shp", "WDPA_WDOECM_Aug2026_Public_1b091e2b51c258eb3b24328044a4a3d6979e00fa2029d7538aef2befd46da362_shp_0",
            "WDPA_WDOECM_Aug2026_Public_1b091e2b51c258eb3b24328044a4a3d6979e00fa2029d7538aef2befd46da362_shp-polygons.shp") %>%
  vect() %>%
  crop(., natl)

mpa2 <- here(INDIR, "WDPA_WDOECM_Aug2026_Public_shp", "WDPA_WDOECM_Aug2026_Public_1b091e2b51c258eb3b24328044a4a3d6979e00fa2029d7538aef2befd46da362_shp_1",
             "WDPA_WDOECM_Aug2026_Public_1b091e2b51c258eb3b24328044a4a3d6979e00fa2029d7538aef2befd46da362_shp-polygons.shp") %>%
  vect() %>%
  crop(., natl)

mpa3 <- here(INDIR, "WDPA_WDOECM_Aug2026_Public_shp", "WDPA_WDOECM_Aug2026_Public_1b091e2b51c258eb3b24328044a4a3d6979e00fa2029d7538aef2befd46da362_shp_2",
             "WDPA_WDOECM_Aug2026_Public_1b091e2b51c258eb3b24328044a4a3d6979e00fa2029d7538aef2befd46da362_shp-polygons.shp") %>%
  vect() %>%
  crop(., natl)

mpa_all <- rbind(mpa1, mpa2, mpa3) #%>%
  # union() # TODO RUN THIS

writeVector(mpa_all, filename = here(OUTDIR, "mpas.gpkg"), overwrite = TRUE) # save file
