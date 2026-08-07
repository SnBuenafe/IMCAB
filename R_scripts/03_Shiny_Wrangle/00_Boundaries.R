# DESCRIPTION: Load land boundaries
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 05/08/2026


# Preliminaries -----------------------------------------------------------

# load packages
library(tidyverse)
library(here)
library(sf)
library(terra)
library(rnaturalearth)


# Load land boundaries ----------------------------------------------------

# Load land shapefile
land <- ne_countries(scale = "large", type = "countries")


# Make boundaries around N. Atlantic --------------------------------------

natl <- rast(here("Data", "natl_raster.tif"))
natl_boundaries <- st_bbox(natl)
