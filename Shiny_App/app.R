# Load packages

library(shiny)
library(shinycssloaders)
library(bslib)
library(ggplot2)
library(dplyr)
library(readr)
library(here)
library(terra)
library(sf)
library(tidyterra)
library(ggnewscale)
library(purrr)
library(RColorBrewer)

options(spinner.color="#2b8cbe", spinner.color.background="#ffffff", spinner.size=2)

# UI ----------------------------------------------------------------------

ui <- page_sidebar(
  title = "Important Marine Climate Areas Workshop",

  sidebar = sidebar(
    "Inputs for plotting",
    bg = "white",
    accordion(
      accordion_panel(
        width = "100px",
        "Climate-smart areas",
        checkboxGroupInput("climate_smart_areas",
                           "Select climate-smart areas:",
                           choices = list("Climate refugia" = "climate_refugia",
                                          "Climate adaptation hotspots" = "adaptation_hotspots"),
                           selected = c("climate_refugia")),

        conditionalPanel(
          condition = "input.climate_smart_areas.includes('climate_refugia')",
          radioButtons("domain_refugia",
                      "Select domain for climate refugia:",
                      choices = list("Surface" = "tos",
                                    "Bottom" = "tob")
          ),
          radioButtons("data_refugia",
              "Identify climate refugia using:",
              choices = list("Earth System Models (global coverage)" = "ESM",
                            "Atlantic Climate Model (regional coverage)" = "ACM"),
              selected = c("ESM")),
          radioButtons("scenario_refugia",
              "Select scenario for climate refugia:",
              choices = list("SSP1-2.6" = "ssp126",
                            "SSP2-4.5" = "ssp245",
                            "SSP3-7.0" = "ssp370",
                            "SSP5-8.5" = "ssp585"),
                          selected = c("ssp370")),
          radioButtons("timeperiod_refugia:",
              "Select time period for climate refugia:",
              choices = list("Near-future (2015-2050)" = "near-future",
                            "Far-future (2051-2100)" = "far-future"),
              selected = c("near-future"))
        ),

        conditionalPanel(
          condition = "input.climate_smart_areas.includes('adaptation_hotspots')",
          radioButtons("scenario_hotspots",
              "Select scenario for climate-adaptation hotspots:",
              choices = list("SSP1-2.6" = "ssp126",
                            "SSP2-4.5" = "ssp245",
                            "SSP3-7.0" = "ssp370",
                            "SSP5-8.5" = "ssp585"),
                          selected = c("ssp370"))
        ),
      ),
      accordion_panel(
        "Projected climate data",
        radioButtons("climate_layers",
                     "Select projected climate data:",
                     choices = list("Rate of warming (degrees C)" = "temperature",
                                    "Rate of ocean acidification (pH)" = "phos",
                                    "Rate of ocean deoxygenation (o2)" = "o2os",
                                    "Rate of change in primary productivity (NPP)" = "intpp",
                                    "Sum of annual cumulative MHW intensity" = "mhw",
                                    "None" = "none"),
                     selected = c("none")),

        conditionalPanel(
          condition = "input.climate_layers == 'temperature'",
          radioButtons("domain_climate_layers",
            "Select domain for warming:",
                      choices = list("Surface" = "tos",
                                    "Bottom" = "tob")),
          radioButtons("timeperiod_climate_layers",
            "Select time period for warming:",
                      choices = list("Near-future (2015-2050)" = "near-future",
                            "Far-future (2051-2100)" = "far-future"),
                      selected = c("near-future")),
          ),
        radioButtons("scenario_climate_layers",
              "Select scenario for climate layers:",
              choices = list("SSP1-2.6" = "ssp126",
                            "SSP2-4.5" = "ssp245",
                            "SSP3-7.0" = "ssp370",
                            "SSP5-8.5" = "ssp585"))
      ),
      accordion_panel(
        "Non-climate layers",
        checkboxGroupInput("important_areas",
                           "Select 'Important Area' layers:",
                           choices = list("Important Marine Mammal Areas (IMMA) (non-migratory)" = "imma_non-migratory",
                                          "Important Marine Mammal Areas (IMMA) (migratory)" = "imma_migratory",
                                          "Important Shark and Ray Areas (ISRA) (non-migratory)" = "isra_non-migratory",
                                          "Important Shark and Ray Areas (ISRA) (migratory)" = "isra_migratory",
                                          "Key Biodiversity Areas" = "kba",
                                          "Ecologically or Biologically Significant Marine Areas" = "ebsa")),
        checkboxGroupInput("sectoral_areas",
                           "Select areas defined by other sectoral bodies:",
                           choices = list("NAFO Vulnerable Marine Ecosystems (VME) and Seamount Closures" = "nafo_closures",
                                          "NEAFC Vulnerable Marine Ecosystems (VME)" = "neafc_closures",
                                          "ISA Exploration Sites" = "isa")),
        checkboxGroupInput("abmt",
                           "Select MPAs and other areas of conservation interest",
                           choices = list("Marine Protected Areas and other area-based management tools" = "mpa",
                                          "NEAFC Seasonal Closures" = "neafc_fish_closures")),
        checkboxGroupInput("boundaries",
                           "Adding jurisdictional boundaries:",
                           choices = list("Exclusive Economic Zones (EEZ)" = "eez"))
      ),
      # Action button to update plots
      actionButton("update_plot", "Plot",
                   class = "btn-primary",
                   width = "100%")
    )
  ),
  accordion(
    open = "North Atlantic Plot",
    accordion_panel(
      "North Atlantic Plot",
      withSpinner(plotOutput("natl_plot", width = "100%", height = "700px"), type = 5)
    )
  ))


# Server ------------------------------------------------------------------

server <- function(input, output, session) {

  output$natl_plot <- renderPlot({

    gg <- ggplot() # Make default plot

    # Climate layers
    if(!is.null(input$climate_layers)) {

      if(input$climate_layers != "none") {
        
        # load climate layers
        climate_data <- shinyLoad_climate_layers(input$climate_layers, input$scenario_climate_layers, input$domain_climate_layers, input$timeperiod_climate_layers)

        # Make plot
        gg <- gg +
          shinyPlot_climate_layers(climate_data, input$climate_layers, input$domain_climate_layers)

      }

    }

    # Climate-smart areas
    if(!is.null(input$climate_smart_areas)) {

      # load cliamte-smart areas
      climate_smart_areas <- shinyLoad_climate_smart_areas(input$climate_smart_areas, input$data_refugia, input$domain_refugia, input$timeperiod_refugia, input$scenario_refugia, input$scenario_hotspots)

      # Make plot
      gg <- gg +
        shinyPlot_climate_smart_areas(input$climate_smart_areas, climate_smart_areas)

    }

    # Boundaries
    if("eez" %in% input$boundaries) {
      # load eez
      eez <- here("Data", "Raw", "World_EEZ_v12_20231025", "eez_boundaries_v12.shp") %>%
        vect()

      # plot eez
      gg <- gg +
        geom_sf(data = eez, color = "grey30", fill = "NA", size = 0.7)
    }

    # Important Areas
    if(!is.null(input$important_areas)) {
      gg <- gg +
        shinyLoad_important_areas(input$important_areas)
    }

    # Sectoral areas
    if(!is.null(input$sectoral_areas)) {
      gg <- gg +
        shinyLoad_sectoral_areas(input$sectoral_areas)
    }

    # ABMTs
    if(!is.null(input$abmt)) {
      gg <- gg +
        shinyLoad_abmts(input$abmt)
    }


# DEFAULT PLOT ------------------------------------------------------------

    gg +
      geom_sf(data = land, fill = "grey64", color = "black") +
      coord_sf(xlim = natl_boundaries$xlim, ylim = natl_boundaries$ylim) +
      theme_bw() +
      theme(legend.text = element_text(size = 15, color = "black"),
            legend.title = element_text(size = 15, color = "black"),
            axis.text = element_text(size = 12, color = "black"),
            axis.ticks = element_line(linewidth = 1, color = "black"),
            panel.border = element_rect(linewidth = 1.5, color = "black"))
  }) %>%
    bindEvent(input$update_plot)

}

# Create Shiny app ----
shinyApp(ui = ui, server = server)
