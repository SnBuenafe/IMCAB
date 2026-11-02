# DESCRIPTION: Loading and plotting MPAs and NEAFC Fisheries Closures in Shiny App
# Written by: Tin Buenafe
# Last modified: 02/11/2026

shinyLoad_abmts <- function(abmt) {

  # empty list
  ggList <- list()

  # MPAs
  if("mpa" %in% abmt) {
    mpa <- here("Data", "Shiny_Data", "mpas.gpkg") %>%
      vect() %>%
      as.polygons()

    ggList <- list(ggList,
      new_scale_fill(),
      new_scale_color(),
      geom_sf(data = mpa, aes(color = "MPAs", fill = "MPAs"), size = 1, alpha = 0.9),
      scale_color_manual(name = "",
                values = "#434a59",
                guide = guide_legend(order = 2),
                aesthetics = c("fill", "color"),
                na.value = NA))
  }

  # NEAFC Seasonal Closures
  if("neafc_fish_closures" %in% abmt) {
    closures <- here("Data", "Shiny_Data", "neafc_fish_closures.gpkg") %>% 
      vect()

    ggList <- list(ggList,
      new_scale_fill(),
      new_scale_color(),
      geom_sf(data = closures, aes(fill = CATEGORY, color = CATEGORY), alpha = 0.7, size = 0.5),
      scale_fill_manual(name = "NEAFC Seasonal Closures",
              values = c("Haddock Closures" = "#DCA5A5",
                          "Blue Ling Closures" = "#606B73",
                          "Redfish Closures" = "#E6625D"),
              aesthetics = c("color", "fill"),
              guide = guide_legend(order = 14))
      )
  }

  return(ggList)
        
}