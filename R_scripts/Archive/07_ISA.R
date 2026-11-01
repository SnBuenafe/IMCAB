# DESCRIPTION: Clean up ISA areas of concern
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 11/08/2026

# Preliminaries -----------------------------------------------------------

# load packages
library(tidyverse)
library(here)
library(terra)
library(tidyterra)
library(sf)
library(rnaturalearth)

# Define directories
APEI_DIR <- here("Data", "Raw", "ISA_APEI")
ISA_DIR <- here("Data", "Raw", "ISA_Exploration_Reserved_Areas")
OUTDIR <- here("Data", "Shiny_Data")

# load natl raster & making a bigger buffer
natl <- rast(here("Data", "natl_raster.tif")) %>%
  as.polygons() %>%
  st_as_sf() %>%
  st_buffer(20)

# Loading land just for plotting
land <- ne_countries(scale = "large", type = "countries")

# Areas of Particular Environmental Interest (APEI) -----------------------

apei <- here(APEI_DIR, "ISAwebsite_APEIs", "ISAwebsite_APEIs.shp") %>%
  vect()

# there's none in the N.Atl
ggplot() +
  geom_sf(data = apei, fill = "red") +
  geom_sf(data = land, fill = "grey64", color = "black")

# Exploration areas -------------------------------------------------------

# Cobalt-rich ferromanganese crusts
crfc <- here(ISA_DIR, "ISAwebsite_fclContractAreasCRFC", "ISAwebsite_fclContractAreasCRFC.shp") %>%
  vect()

# there's none in the N.Atl
ggplot() +
  geom_sf(data = crfc, color = "red", size = 5) +
  geom_sf(data = land, fill = "grey64", color = "black")

# Polymetallic nodules
pmn <- here(ISA_DIR, "ISAwebsite_fclContractAreasPMN", "ISAwebsite_fclContractAreasPMN.shp") %>%
  vect()

# there's none in the N.Atl as well
ggplot() +
  geom_sf(data = pmn, color = "red", size = 5) +
  geom_sf(data = land, fill = "grey64", color = "black")

# Polymetallic sulphides
pms <- here(ISA_DIR, "ISAwebsite_fclContractAreasPMS", "ISAwebsite_fclContractAreasPMS.shp") %>%
  vect()

# there's some in the N.Atl!
ggplot() +
  geom_sf(data = pms, color = "red", size = 5) +
  geom_sf(data = land, fill = "grey64", color = "black")

pms <- pms %>%
  crop(., natl) %>%
  mutate(CATEGORY = "Polymetallic Sulphides") %>%
  subset("CATEGORY")

isa_exploration <- rbind(pms) # save exploration areas

writeVector(isa_exploration, filename = here(OUTDIR, "isa_exploration.gpkg"), overwrite = TRUE) # save file


# Reserved areas ----------------------------------------------------------

# Cobalt-rich ferromanganese crusts
crfc <- here(ISA_DIR, "ISAwebsite_fclContractAreasCRFCres", "ISAwebsite_fclContractAreasCRFCres.shp") %>%
  vect()

# none in the N.Atl
ggplot() +
  geom_sf(data = crfc, color = "red", size = 5) +
  geom_sf(data = land, fill = "grey64", color = "black")

# Polymetallic nodules
pmn <- here(ISA_DIR, "ISAwebsite_fclContractAreasPMNres", "ISAwebsite_fclContractAreasPMNres.shp") %>%
  vect()

# also none in the N.Atl
ggplot() +
  geom_sf(data = pmn, color = "red", size = 5) +
  geom_sf(data = land, fill = "grey64", color = "black")
