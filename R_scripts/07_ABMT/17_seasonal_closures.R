# DESCRIPTION: Clean up NEAFC seasonal closures
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 01/11/2026

# Preliminaries -----------------------------------------------------------

# load packages
library(tidyverse)
library(here)
library(terra)
library(tidyterra)
library(rnaturalearth)
library(readxl)
library(sf)

# Define directories
NAFO_DIR <- here("Data", "Raw", "VMEs", "NAFO")
NEAFC_DIR <- here("Data", "Raw", "VMEs", "NEAFC")
OUTDIR <- here("Data", "Shiny_Data")

# load natl raster & making a bigger buffer
natl <- rast(here("Data", "natl_raster.tif")) %>%
  as.polygons() %>%
  st_as_sf() %>%
  st_buffer(20)

# Loading land just for plotting
land <- ne_countries(scale = "large", type = "countries")

# NEAFC Seasonal closures ------------------------------------------------

# Haddock closures

neafc_haddock <- here(NEAFC_DIR, "haddock_box.xlsx") %>%
  read_excel()

neafc_haddock <- c(min(neafc_haddock$LON), max(neafc_haddock$LON), min(neafc_haddock$LAT), max(neafc_haddock$LAT)) %>%
  ext() %>%
  as.polygons(crs = crs(natl))

neafc_haddock$CATEGORY = "Haddock Closures"

# Blue ling seasonal closures

neafc_ling <- here(NEAFC_DIR, "blue_ling_seasonal_closure.xlsx") %>%
  read_excel() %>%
  mutate(LAT_SPLIT = str_split(LAT, "[^0-9]+"),
         LON_SPLIT = str_split(LON, "[^0-9]+")) %>%  # convert to decimal degrees
  unnest_wider(c(LAT_SPLIT, LON_SPLIT), names_sep = "_") %>%
  mutate(across(starts_with("LAT_"), ~as.numeric(.x))) %>%
  mutate(across(starts_with("LON_"), ~as.numeric(.x))) %>%
  mutate(LAT = LAT_SPLIT_1 + (LAT_SPLIT_2/60) + (LAT_SPLIT_3/3600),
         LON = -(LON_SPLIT_2 + (LON_SPLIT_3/60) + (LON_SPLIT_4/3600)))

neafc_ling <- c(min(neafc_ling$LON), max(neafc_ling$LON), min(neafc_ling$LAT), max(neafc_ling$LAT)) %>%
  ext() %>%
  as.polygons(crs = crs(natl))

neafc_ling$CATEGORY = "Blue Ling Closures"

# Redfish Closures (in Irminger Sea)

neafc_redfish <- here(NEAFC_DIR, "IrmingerSeaClosure-shapefiles", "RedfishClosure.shp") %>%
  vect() %>%
  crop(., natl) %>%
  mutate(CATEGORY = "Redfish Closures")

# Combine all closures

neafc_fish_closures <- rbind(neafc_haddock, neafc_ling, neafc_redfish) %>%
  subset("CATEGORY")

ggplot() +
  geom_sf(data = neafc_fish_closures, aes(fill = CATEGORY))

writeVector(neafc_fish_closures, here(OUTDIR, "neafc_fish_closures.gpkg"), overwrite = TRUE) # save file
