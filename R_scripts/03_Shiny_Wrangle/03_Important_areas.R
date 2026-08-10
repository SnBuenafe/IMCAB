# DESCRIPTION: Preprocess important areas for shiny app
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 06/08/2026


# Preliminaries -----------------------------------------------------------

# Load packages
library(tidyverse)
library(here)
library(terra)
library(rnaturalearth)
library(tidyterra)
library(sf)

# Define directories
IMPTDIR <- here("Data", "Raw", "Important_Areas")
OUTDIR <- here("Data", "Shiny_Data")

# load natl raster & making a bigger buffer
natl <- rast(here("Data", "natl_raster.tif")) %>%
  as.polygons() %>%
  st_as_sf() %>%
  st_buffer(20)

# Load land shapefile
land <- ne_countries(scale = "large", type = "countries")


# Important Marine Mammal Areas -------------------------------------------

imma <- here(IMPTDIR, "imma", "iucn-imma.gpkg") %>% # Load IMMAs
  vect() %>%
  crop(., natl) %>%
  makeValid() # fix wrong geometries

# Migratory IMMAs
imma_mig <- imma %>%
  filter(str_detect(Criteria, pattern = "C3")) %>%
  aggregate(dissolve = TRUE) # dissolve everything without the borders

writeVector(imma_mig, here(OUTDIR, "imma_migratory_natl.gpkg"), overwrite = TRUE) # save file

# Non-migratory IMMAs
imma_non_mig <- imma %>%
  filter(!str_detect(Criteria, pattern = "C3")) %>%
  aggregate(dissolve = TRUE) # dissolve everything without the borders

writeVector(imma_non_mig, here(OUTDIR, "imma_non-migratory_natl.gpkg"), overwrite = TRUE) # save file

# Important Shark and Ray Areas -------------------------------------------

isra <- here(IMPTDIR, "isra", "isra_all.shp") %>% # load ISRAs
  vect() %>%
  crop(., natl) %>%
  makeValid() # fix wrong geometries

# Migratory ISRAs
isra_mig <- isra %>%
  filter(str_detect(QuerySubcr, pattern = "C4")) %>%
  aggregate(dissolve = TRUE) # dissolve everything without the borders

writeVector(isra_mig, here(OUTDIR, "isra_migratory_natl.gpkg"), overwrite = TRUE) # save file

# Non-migratory ISRAs
isra_non_mig <- isra %>%
  filter(!str_detect(QuerySubcr, pattern = "C4")) %>%
  aggregate(dissolve = TRUE) # dissolve everything without the borders

ggplot() +
  geom_sf(data = isra_non_mig, aes(fill = QuerySubcr))

writeVector(isra_non_mig, here(OUTDIR, "isra_non-migratory_natl.gpkg"), overwrite = TRUE) # save file


# Ecologically or Biologically Significant Marine Areas -------------------------

ebsa <- here(IMPTDIR, "ebsa", "Ecologically_or_Biologically_Significant_Marine_Areas_(EBSAs).shp") %>%
  vect() %>%
  project(., "EPSG:4326") %>%
  crop(., natl) %>%
  makeValid() %>% # fix wrong geometries
  aggregate(dissolve = TRUE) # dissolve everything without the borders

writeVector(ebsa, here(OUTDIR, "ebsa_natl.gpkg"), overwrite = TRUE) # save file


# Key Biodiversity Areas --------------------------------------------------

kba <- here(IMPTDIR, "kba", "KBAsGlobal_2025_September_02_POL.shp") %>%
  vect() %>%
  project(., "EPSG:4326") %>%
  crop(., natl) %>%
  makeValid() %>% # fix wrong geometries
  aggregate(dissolve = TRUE) # dissolve everything without the borders

writeVector(kba, here(OUTDIR, "kba_natl.gpkg"), overwrite = TRUE) # save file


# Trying plots ------------------------------------------------------------

# gg <- ggplot() +
#   geom_spatvector(data = kba, color = "red") +
#   geom_sf(data = land, color = "black", fill = "grey64") +
#   coord_sf(xlim = st_bbox(natl)$xlim, ylim = st_bbox(natl)$ylim)
# ggsave(here("tmp.png"), plot = gg, width = 15, height = 10)
