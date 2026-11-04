# DESCRIPTION: Plotting the ACM model outputs for Supp Mat
# Written by: Tin Buenafe
# Last modified: 03/11/2026


# Preliminaries ----------------------------------------------------------

# Load packages
library(here)
library(terra)
library(tidyverse)
library(tidyterra)
library(RColorBrewer)

# Set directories
ACM_DIR <- here("Data", "Processed", "Raw_Metrics", "ACM")
FIG_DIR <- here("Figures")

# Define preliminaries
TIMEFRAMES <- c("near-future", "far-future")
DOMAINS <- c("surface", "bottom")

# Load land
land <- here("Data", "global_land.rds") %>% 
  read_rds()

# Plotting ACM outputs ---------------------------------------------------

# Function
pplot_acm <- function(TIMEFRAME, DOMAIN) {

  # Load file
  acm_rw <- here(ACM_DIR, paste0("ACM_temp_", DOMAIN, "_monmean_", TIMEFRAME, "_temporal_trend.tif")) %>% 
    rast() %>% 
    trim()

  brew_colors <- brewer.pal(n = 11, name = "RdBu")
  cont_brew <- colorRampPalette(brew_colors)

  # Plot
  gg <- ggplot() +
    geom_spatraster(data = acm_rw, aes(fill = slpTrends)) +
    scale_fill_continuous(palette = rev(cont_brew(50)),
                          na.value = NA,
                          limits = c(-0.005, 0.005),
                          n.breaks = 3,
                          oob = scales::squish,
                        ) +
    geom_sf(data = land, fill = "grey64", color = "black") +
    coord_sf(xlim = c(ext(acm_rw)$xmin, ext(acm_rw)$xmax), 
            ylim = c(ext(acm_rw)$ymin, ext(acm_rw)$ymax)) +
    theme_bw() +
    theme(panel.border = element_rect(color = "black", linewidth = 3),
          axis.ticks = element_line(color = "black", linewidth = 1.5),
          axis.ticks.length = unit(0.1, "cm"))

  ggsave(filename = here(FIG_DIR, paste0("ACM_", DOMAIN, "_", TIMEFRAME, "_roc.png")), plot = gg, height = 10, width = 12, dpi = 300)

}

l <- expand_grid(TIMEFRAME = TIMEFRAMES, DOMAIN = DOMAINS)
pwalk(l, pplot_acm)