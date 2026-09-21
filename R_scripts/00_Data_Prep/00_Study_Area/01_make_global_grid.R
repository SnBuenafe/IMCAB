# DESCRIPTION: Create global domain
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 16/09/2026

# PRELIMINARIES -----------------------------------------------------------

# Load packages
library(here)
library(tidyverse)
library(terra)
library(sf)
library(rnaturalearth)
library(tmap)

# Define directories
OUTDIR <- here("Data")

# Define projection
sf_use_s2(FALSE)
longlat <- "EPSG:4326"

# Load land shapefile
land <- ne_countries(scale = "large", type = "countries")
write_rds(land, here("Data", "global_land.rds")) # save land

# Load oceans
oceans <- ne_download(scale = "large", category = "physical", type = "geography_marine_polys", returnclass = "sf")

# Make a box around the North Atlantic
natl_box <- c("xmin" = -95, "xmax" = 12, "ymin" = 30, "ymax" = 70) %>%
  st_bbox() %>%
  st_as_sfc()
st_crs(natl_box) <- longlat

# Intersect oceans with just the N.Atl
oceans_filt <- st_intersection(oceans, natl_box)

# Plot to check that everything is correct
ggplot() +
  geom_sf(data = oceans_filt, aes(fill = name)) +
  geom_sf(data = land, color = "grey64", fill = "grey64") +
  coord_sf(xlim = st_bbox(oceans_filt)$xlim, ylim = st_bbox(oceans_filt)$ylim) +
  theme_bw()

# Make grid ---------------------------------------------------------------

# Define resolution of grid
res <- 0.25 # quarter degree global resolution
glob_ras <- rast(ncols = 360 * 4, nrows = 180 * 4, resolution = res, crs = longlat)
ncell(glob_ras) # check how many cells are there
glob_ras[] <- 1 # add values to global raster

# Mask the extent of the land files
glob_ras <- mask(glob_ras, mask = land, inverse = TRUE, touches = TRUE) # masking cells that touch land

# Plot
plot(glob_ras)

# Save global grid
writeRaster(glob_ras, here(OUTDIR, "global_raster.tif"), filetype = "GTiff", overwrite = TRUE)

# Make grid for N.Atl -----------------------------------------------------

natl_ras <- crop(glob_ras, oceans_filt, mask = TRUE, touches = TRUE) # masking cells that DO NOT touch the oceans/seas within the N.Atl

# Save N.Atl grid
writeRaster(natl_ras, here(OUTDIR, "natl_raster.tif"), filetype = "GTiff", overwrite = TRUE)
