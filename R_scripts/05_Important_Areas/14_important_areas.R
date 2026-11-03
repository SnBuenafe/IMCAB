# DESCRIPTION: Preprocess important areas for shiny app
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 31/10/2026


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
  filter(str_detect(Criteria, pattern = "C3"))

# Plot
ggplot() +
  geom_sf(data = imma_mig, aes(fill = Criteria), color = NA) +
  geom_sf(data = land, fill = "grey64", color = "black") +
  coord_sf(xlim = st_bbox(imma_mig)$xlim, ylim = st_bbox(imma_mig)$ylim) +
  theme_bw()

# ggsave(filename = here("Figures", "IMMA_Non-migratory.png"), width = 10, height = 5)

# imma_mig <- imma_mig %>%
#   aggregate(dissolve = TRUE) # dissolve -everything without the borders

writeVector(imma_mig, here(OUTDIR, "imma_migratory_natl.gpkg"), overwrite = TRUE) # save file

# Non-migratory IMMAs
imma_non_mig <- imma %>%
  filter(!str_detect(Criteria, pattern = "C3")) %>% 
  st_as_sf() %>% # for some reason makeValid() was not working
  st_make_valid() %>% 
  vect() # then coverting back to spatvector

# Plot
ggplot() +
  geom_sf(data = imma_non_mig, aes(fill = Criteria), color = NA) +
  geom_sf(data = land, fill = "grey64", color = "black") +
  coord_sf(xlim = st_bbox(imma_non_mig)$xlim, ylim = st_bbox(imma_non_mig)$ylim) +
  theme_bw()

# ggsave(filename = here("Figures", "IMMA_Migratory.png"), width = 12, height = 7)

# imma_non_mig <- imma_non_mig %>%
#   aggregate(dissolve = TRUE) # dissolve everything without the borders

writeVector(imma_non_mig, here(OUTDIR, "imma_non-migratory_natl.gpkg"), overwrite = TRUE) # save file

# Important Shark and Ray Areas -------------------------------------------

isra <- here(IMPTDIR, "isra", "isra_all.shp") %>% # load ISRAs
  vect() %>%
  crop(., natl) %>%
  makeValid() # fix wrong geometries

# Migratory ISRAs
isra_mig <- isra %>%
  filter(str_detect(QuerySubcr, pattern = "C4"))

# Plot
ggplot() +
  geom_sf(data = isra_mig, aes(fill = Criteria), color = NA) +
  geom_sf(data = land, fill = "grey64", color = "black") +
  coord_sf(xlim = st_bbox(isra_mig)$xlim, ylim = st_bbox(isra_mig)$ylim) +
  theme_bw()

# ggsave(filename = here("Figures", "ISRA_Migratory.png"), width = 12, height = 7)

# isra_mig <- isra_mig %>%
#   aggregate(dissolve = TRUE) # dissolve everything without the borders

writeVector(isra_mig, here(OUTDIR, "isra_migratory_natl.gpkg"), overwrite = TRUE) # save file

# Non-migratory ISRAs
isra_non_mig <- isra %>%
  filter(!str_detect(QuerySubcr, pattern = "C4")) %>% 
  st_as_sf() %>% # for some reason makeValid() was not working
  st_make_valid() %>% 
  vect() # then coverting back to spatvector

# Remove invalid polygon
x <- which(is.valid(isra_non_mig))
isra_non_mig <- isra_non_mig[x]

# Remove Norway Jurisdiction (invalid polygon as well)
isra_non_mig <- isra_non_mig %>% 
  filter(Jurisdicti != "Norway")

# Plot
ggplot() +
  geom_sf(data = isra_non_mig, aes(fill = Criteria), color = NA) +
  geom_sf(data = land, fill = "grey64", color = "black") +
  coord_sf(xlim = st_bbox(isra_non_mig)$xlim, ylim = st_bbox(isra_non_mig)$ylim) +
  theme_bw()

ggsave(filename = here("Figures", "ISRA_Non-migratory.png"), width = 12, height = 7)

# isra_non_mig <- isra_non_mig %>%
#   aggregate(dissolve = TRUE) # dissolve everything without the borders

# ggplot() +
#   geom_sf(data = isra_non_mig, aes(fill = QuerySubcr))

writeVector(isra_non_mig, here(OUTDIR, "isra_non-migratory_natl.gpkg"), overwrite = TRUE) # save file


# Ecologically or Biologically Significant Marine Areas -------------------------

ebsa <- here(IMPTDIR, "ebsa", "Ecologically_or_Biologically_Significant_Marine_Areas_(EBSAs).shp") %>%
  vect() %>%
  project(., "EPSG:4326") %>%
  crop(., natl) %>%
  makeValid() # fix wrong geometries

ggplot() +
  geom_sf(data = ebsa, aes(fill = NAME), color = NA) +
  geom_sf(data = land, fill = "grey64", color = "black") +
  coord_sf(xlim = st_bbox(ebsa)$xlim, ylim = st_bbox(ebsa)$ylim) +
  theme_bw() +
  theme(legend.position = "bottom")

# ggsave(filename = here("Figures", "EBSA.png"), width = 25, height = 10)

# ebsa <- ebsa %>%
#   aggregate(dissolve = TRUE) # dissolve everything without the borders

writeVector(ebsa, here(OUTDIR, "ebsa_natl.gpkg"), overwrite = TRUE) # save file


# Key Biodiversity Areas --------------------------------------------------

kba <- here(IMPTDIR, "kba", "KBAsGlobal_2025_September_02_POL.shp") %>%
  vect() %>%
  project(., "EPSG:4326") %>%
  crop(., natl) %>%
  makeValid() # fix wrong geometries

ggplot() +
  geom_sf(data = kba, aes(fill = Region), color = NA) +
  geom_sf(data = land, fill = "grey64", color = "black") +
  coord_sf(xlim = st_bbox(kba)$xlim, ylim = st_bbox(kba)$ylim) +
  theme_bw()

# ggsave(filename = here("Figures", "KBA.png"), width = 25, height = 10)

# kba <- kba %>%
#   aggregate(dissolve = TRUE) # dissolve everything without the borders

writeVector(kba, here(OUTDIR, "kba_natl.gpkg"), overwrite = TRUE) # save file


# Trying plots ------------------------------------------------------------

# gg <- ggplot() +
#   geom_spatvector(data = kba, color = "red") +
#   geom_sf(data = land, color = "black", fill = "grey64") +
#   coord_sf(xlim = st_bbox(natl)$xlim, ylim = st_bbox(natl)$ylim)
# ggsave(here("tmp.png"), plot = gg, width = 15, height = 10)
