# DESCRIPTION: Cropping world marine heritage sites and MPAs to N.Atl
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 10/08/2026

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


# World Heritage Sites ----------------------------------------------------

# Load file
wh <- here(INDIR, "WorldMarineHeritageSites_v2", "WorldMarineHeritageSites_v2.shp") %>%
  vect()

# Crop World Heritage Sites to within the N.Atl
wh_cropped <- crop(wh, natl)

writeVector(wh_cropped, filename = here(OUTDIR, "world_marine_heritage_sites.gpkg"), overwrite = TRUE) # save file

ggplot() +
  geom_spatvector(data = wh_cropped, aes(fill = FULL_NAME), color = NA) +
  scale_fill_viridis_d(option = "A")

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
