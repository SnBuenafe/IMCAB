# DESCRIPTION: Clean up RFMO areas
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 11/08/2026


# Preliminaries -----------------------------------------------------------

# load packages
library(tidyverse)
library(here)
library(terra)
library(tidyterra)
library(rnaturalearth)
library(readxl)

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

# NAFO closures -----------------------------------------------------------

# VMEs
nafo_vme <- here(NAFO_DIR, "NAFO_VME_closures_2022", "NAFO_VME_closures_2022.shp") %>%
  vect() %>%
  crop(., natl) %>%
  mutate(CATEGORY = "VMEs")
plot(nafo_vme)

# Seamounts
nafo_seamounts <- here(NAFO_DIR, "Seamounts2022poly", "Seamounts2022poly.shp") %>%
  vect() %>%
  crop(., natl) %>%
  mutate(CATEGORY = "Seamount Closures")
plot(nafo_seamounts)

# Combine the two datasets
nafo_closures <- rbind(nafo_vme, nafo_seamounts)

ggplot() +
  geom_sf(data = nafo_closures, aes(fill = CATEGORY))

writeVector(nafo_closures, here(OUTDIR, "nafo_vmes.gpkg"), overwrite = TRUE) # save file


# NEAFC closures ----------------------------------------------------------

# Altair seamount closures

neafc_vme_altair <- here(NEAFC_DIR, "mid-atlantic-vme-closures", "altair.shp") %>%
  vect(crs = crs(natl)) %>%
  crop(., natl) %>%
  mutate(CATEGORY = "Altair Seamounts")
neafc_vme_altair
plot(neafc_vme_altair)

# Antialtair seamount closures

neafc_vme_antialtair <- here(NEAFC_DIR, "mid-atlantic-vme-closures", "antialtair.shp") %>%
  vect(crs = crs(natl)) %>%
  crop(., natl) %>%
  mutate(CATEGORY = "Antialtair Seamounts")
neafc_vme_antialtair
plot(neafc_vme_antialtair)

# Mid-atlantic ridge VMEs

neafc_vme_midmar <- here(NEAFC_DIR, "mid-atlantic-vme-closures", "midmar.shp") %>%
  vect(crs = crs(natl)) %>%
  crop(., natl) %>%
  mutate(CATEGORY = "Mid Atlantic Ridge")
neafc_vme_midmar
plot(neafc_vme_midmar)

neafc_vme_northernmar <- here(NEAFC_DIR, "mid-atlantic-vme-closures", "northenmar.shp") %>%
  vect(crs = crs(natl)) %>%
  crop(., natl) %>%
  mutate(CATEGORY = "Mid Atlantic Ridge")
neafc_vme_northernmar
plot(neafc_vme_northernmar)

neafc_vme_southernmar <- here(NEAFC_DIR, "mid-atlantic-vme-closures", "southernmar.shp") %>%
  vect(crs = crs(natl)) %>%
  crop(., natl) %>%
  mutate(CATEGORY = "Mid Atlantic Ridge")
neafc_vme_southernmar
plot(neafc_vme_southernmar)

# Hatton Rockall Closures

hr_files <- list.files(here(NEAFC_DIR, "hr_shape_files_2018"), pattern = "*.shp")

phatton <- function(x) {

  neafc_hr <- here(NEAFC_DIR, "hr_shape_files_2018", x) %>%
    vect(crs = crs(natl)) %>%
    crop(., natl)

  neafc_hr$CATEGORY = "Hatton-Rockall Closures"

  return(neafc_hr)
}

neafc_hr_closures <- map(hr_files, phatton) %>%
  reduce(rbind) %>%
  subset(., "CATEGORY")

# Combine all VMEs into one
neafc_closures <- rbind(neafc_vme_altair, neafc_vme_antialtair, neafc_vme_midmar, neafc_vme_northernmar, neafc_vme_southernmar,
                        neafc_hr_closures)

ggplot() +
  geom_sf(data = neafc_closures, aes(fill = CATEGORY))

writeVector(neafc_closures, here(OUTDIR, "neafc_vmes.gpkg"), overwrite = TRUE) # save file

# try plotting everything
ggplot() +
  geom_sf(data = land, fill = "grey60", color = "black") +
  geom_sf(data = neafc_vme_altair, color = "red", size = 2, fill = NA) +
  geom_sf(data = neafc_vme_antialtair, color = "blue", size = 2, fill = NA) +
  geom_sf(data = neafc_vme_midmar, color = "orange", size = 2, fill = NA) +
  geom_sf(data = neafc_vme_northernmar, color = "pink", size = 2, fill = NA) +
  geom_sf(data = neafc_vme_southernmar, color = "yellow", size = 2, fill = NA) +
  geom_sf(data = neafc_hr_closures, color = "skyblue", size = 2, fill = NA) +
  coord_sf(xlim = st_bbox(natl)$xlim, ylim = st_bbox(natl)$ylim)

# NEAFC Seasonal closures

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
