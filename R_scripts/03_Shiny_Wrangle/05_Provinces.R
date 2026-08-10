# DESCRIPTION: Prepare provinces within the N. Atl
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 10/08/2026


# PRELIMINARIES -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(terra)
library(tidyterra)
library(sf)

# Define directories
LME_DIR <- here("Data", "Raw", "lme_shp")
LONG_DIR <- here("Data", "Raw", "longhurst_v4_2010")
MEOW_DIR <- here("Data", "Raw", "meow")
OUTDIR <- here("Data", "Shiny_Data")

# load natl raster & making a bigger buffer
natl <- rast(here("Data", "natl_raster.tif")) %>%
  as.polygons() %>%
  st_as_sf() %>%
  st_buffer(20)

# Large Marine Ecosystems -------------------------------------------------

lme <- here(LME_DIR, "shp", "lme66.shp") %>%
  vect() %>%
  crop(., natl) # crop to within N.Atl
head(lme)

lme <- lme %>% # select the only thing we need
  subset("LME_NAME")
names(lme) <- "CATEGORY" # rename
lme

ggplot() +
  geom_sf(data = lme, aes(fill = CATEGORY))

writeVector(lme, filename = here(OUTDIR, "lme.gpkg"), overwrite = TRUE) # save file

# Longhurst Provinces -----------------------------------------------------

longhurst <- here(LONG_DIR, "Longhurst_world_v4_2010.shp") %>%
  vect() %>%
  crop(., natl) # crop to within N.Atl
head(longhurst)

longhurst <- longhurst %>% # select the only layers we need
  subset("ProvCode")
names(longhurst) <- "CATEGORY" # rename
longhurst

ggplot() +
  geom_sf(data = longhurst, aes(fill = CATEGORY))

writeVector(longhurst, filename = here(OUTDIR, "longhurst.gpkg"), overwrite = TRUE) # save vector

# MEOW --------------------------------------------------------------------

meow <- here(MEOW_DIR, "meow_ecos.shp") %>%
  vect() %>%
  crop(., natl) # crop to within N.Atl
head(meow)

meow <- meow %>% # select only the layers we need
  subset("ECO_CODE")
names(meow) <- "CATEGORY" # rename
meow

ggplot() +
  geom_sf(data = meow, aes(fill = CATEGORY))

writeVector(meow, filename = here(OUTDIR, "meow.gpkg"), overwrite = TRUE)
