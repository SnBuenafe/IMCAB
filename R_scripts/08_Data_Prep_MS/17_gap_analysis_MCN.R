# DESCRIPTION: Do gap analysis using far-future layers
# Written by: Tin Buenafe
# Last modified: 03/11/2026

# Notes:
# Make sure that analyses are ran in 16_ first before running any of the code below

# Preliminaries ----------------------------------------------------------

# Load packages
library(here)
library(tidyverse)
library(terra)
library(tidyterra)
library(sf)
library(ggnewscale)
library(MarConsNetData)
# library(RColorBrewer)

# Developmental version (colors)
# pak::pak("katiesaund/DresdenColor")
library(DresdenColor)

# Set parameters for this gap analysis
TIMEFRAME <- "far-future"
DOMAINS <- c("tos", "tob")

# Set directories
MCN_DIR <- here("Data", "MCN_Layers")
FIG_DIR <- here("Figures")

# Define planning region
pr <- data_bioregion()
write_rds(pr, file = here("Data", "MCN_planningregion.rds"))

# Load land
land <- here("Data", "global_land.rds") %>% 
  read_rds()

# Load climate data
noregret <- here(MCN_DIR, paste0("climate_refugia_noregret.tif")) %>% # load no regret refugia
  rast() %>% 
  subset(str_detect(names(.), pattern = TIMEFRAME))

# Create plotting function
fplot <- function(ras, color) {

  gg <- ggplot() +
    geom_sf(data = pr, color = "grey70", fill = NA, linetype = "dashed", linewidth = 1) +
    geom_spatraster(data = ras, aes(fill = xx), show.legend = FALSE) +
    scale_fill_manual(values = c(`1` = color, `0` = NA), na.value = NA) +
    geom_sf(data = land, fill = "grey64", color = "black") +
    coord_sf(xlim = c(ext(pr)$xmin, ext(pr)$xmax), 
              ylim = c(ext(pr)$ymin, ext(pr)$ymax)) +
    theme_bw() +
    theme(panel.border = element_rect(color = "black", linewidth = 3),
        axis.ticks = element_line(color = "black", linewidth = 1.5),
        axis.ticks.length = unit(0.1, "cm"))
  
  return(gg)

}

# Load MPAs --------------------------------------------------------------

cpcad <- data_CPCAD_areas(pr, zones = FALSE) %>% 
  vect()
names(cpcad)

# Set colors
col <- dresden_palette("whitenight", type = "discrete") %>% 
  colorRampPalette()

# Plot MPAs
gg <- ggplot() +
  geom_sf(data = pr, color = "grey70", fill = NA, linetype = "dashed", linewidth = 1) +
  geom_sf(data = cpcad, aes(fill = NAME_E), show.legend = FALSE) +
  scale_fill_manual(values = col(20)) +
  geom_sf(data = land, fill = "grey64", color = "black") +
  coord_sf(xlim = c(ext(pr)$xmin, ext(pr)$xmax),
          ylim = c(ext(pr)$ymin, ext(pr)$ymax)) +
  theme_bw() +
  theme(panel.border = element_rect(color = "black", linewidth = 3),
    axis.ticks = element_line(color = "black", linewidth = 1.5),
    axis.ticks.length = unit(0.1, "cm"))

ggsave(filename = here(FIG_DIR, "MCN_MPAs.png"), plot = gg, height = 10, width = 12, dpi = 300)

# Checking all of the MPAs
# ggplot() +
#   geom_sf(data = cpcad) + 
#   facet_grid(rows = vars(NAME_E)) +
#   theme_bw()
# ggsave(filename = "fig.png", height = 27, width = 10)

# Find no-regret for surface and bottom ----------------------------------

# Take the intersection of ACM and ESM outputs
noregret_tos <- noregret %>% 
  subset(str_detect(names(.), pattern = "tos")) %>% 
  mutate(xx = ifelse(`ACM_far-future_tos` == 1 & `ESM_far-future_tos` == 1, yes = 1, no = 0)) %>% 
  mutate(xx = as.factor(xx)) %>% 
  subset("xx")
ptos <- fplot(noregret_tos, color = "#fec44f")

ggsave(filename = here(FIG_DIR, "noregret_surface_MCN.png"), plot = ptos, width = 12, height = 10, dpi = 300) # save file

noregret_tob <- noregret %>% 
  subset(str_detect(names(.), pattern = "tob")) %>% 
  mutate(xx = ifelse(`ACM_far-future_tob` == 1 & `ESM_far-future_tob` == 1, yes = 1, no = 0)) %>% 
  mutate(xx = as.factor(xx)) %>% 
  subset("xx")
ptob <- fplot(noregret_tob, color = "#3C678E")

ggsave(filename = here(FIG_DIR, "noregret_bottom_MCN.png"), plot = ptob, width = 12, height = 10, dpi = 300) # save file

# Do gap analysis for representation -------------------------------------

# Ask Ryan how I should do this to pattern after the figure he showed


# Plot all in one map ----------------------------------------------------

gg <- ggplot() +
  geom_sf(data = pr, color = "grey70", fill = NA, linetype = "dashed", linewidth = 1) +
  geom_sf(data = cpcad, aes(fill = NAME_E), show.legend = FALSE) +
  scale_fill_manual(values = col(20)) +
  new_scale_fill() +
  new_scale_color() +
  geom_spatraster(data = noregret_tos, aes(fill = xx), show.legend = FALSE) +
  scale_fill_manual(values = c(`1` = "#fec44f", `0` = NA), na.value = NA) +
  new_scale_fill() +
  new_scale_color() +
  geom_spatraster(data = noregret_tob, aes(fill = xx), show.legend = FALSE) +
  scale_fill_manual(values = c(`1` = "#3C678E", `0` = NA), na.value = NA) +
  geom_sf(data = land, fill = "grey64", color = "black") +
  coord_sf(xlim = c(ext(pr)$xmin, ext(pr)$xmax),
          ylim = c(ext(pr)$ymin, ext(pr)$ymax)) +
  theme_bw() +
  theme(panel.border = element_rect(color = "black", linewidth = 3),
    axis.ticks = element_line(color = "black", linewidth = 1.5),
    axis.ticks.length = unit(0.1, "cm"))

ggsave(filename = here(FIG_DIR, "intersect_MPA_noregret_MCN.png"), plot = gg, width = 12, height = 10, dpi = 300) # save file
