library(shiny)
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


# Load data R scripts -----------------------------------------------------

# loading boundaries
source(here("R_scripts", "02_Shiny_Wrangle", "00_Boundaries.R"))

# UI ----------------------------------------------------------------------

ui <- fluidPage(
  titlePanel("Important Marine Climate Areas Workshop"),

  sidebarLayout(
    sidebarPanel(
      checkboxGroupInput("climate_smart_areas",
                         "Select climate-smart areas:",
                         choices = list("Climate refugia" = "climate_refugia",
                                        "High risk areas" = "high_risk",
                                        "Climate adaptation hotspots" = "adaptation_hotspots"),
                         selected = c("climate_refugia")),

      radioButtons("thresholds",
                   "Set thresholds for climate-smart areas using:",
                   choices = list("Global extent" = "global",
                                  "North Atlantic extent" = "natl"),
                   selected = c("natl")),

      radioButtons("scenario_climate_smart",
                   "Select scenario for climate-smart areas:",
                   choices = list("SSP1-2.6" = "ssp126",
                                  "SSP2-4.5" = "ssp245",
                                  "SSP3-7.0" = "ssp370",
                                  "SSP5-8.5" = "ssp585")),

      checkboxGroupInput("future_biodiversity_layers",
                         "Select future biodiversity layers:",
                         choices = list("Future habitats (2100)" = "future_habitats",
                                        "Potential stepping-stones" = "stepping_stones")),

      radioButtons("scenario_biodiversity",
                   "Select scenario for future biodiversity layers:",
                   choices = list("SSP1-2.6" = "ssp126",
                                  "SSP2-4.5" = "ssp245",
                                  "SSP3-7.0" = "ssp370",
                                  "SSP5-8.5" = "ssp585")),

      radioButtons("climate_layers",
                   "Select projected climate data:",
                   choices = list("Rate of warming (degrees C)" = "tos",
                                  "Rate of ocean acidification (pH)" = "phos",
                                  "Rate of ocean deoxygenation (o2)" = "o2os",
                                  "Rate of change in primary productivity (NPP)" = "intpp",
                                  "Sum of annual cumulative MHW intensity" = "MHW",
                                  "Climate velocity (km/yr)" = "velocity",
                                  "None" = "none")),

      radioButtons("scenario_climate_layers",
                   "Select scenario for climate layers:",
                   choices = list("SSP1-2.6" = "ssp126",
                                  "SSP2-4.5" = "ssp245",
                                  "SSP3-7.0" = "ssp370",
                                  "SSP5-8.5" = "ssp585")),

      checkboxGroupInput("non_climate_layers",
                         "Select non-climate data:",
                         choices = list("Important Marine Mammal Areas (IMMA)" = "imma",
                                        "Important Shark and Ray Areas (ISRA)" = "isra",
                                        "Key Biodiversity Areas" = "kba",
                                        "Ecologically and Biologically Significant Marine Areas" = "ebsa",
                                        "Vulnerable Marine Ecoystems (VME)" = "vme",
                                        "Particularly Sensitive Sea Areas (PSSA)" = "pssa",
                                        "Areas of Particular Environmental Interest (APEI)" = "apei",
                                        "World Heritage Sites" = "unesco",
                                        "Marine Protected Areas and other area-based management tools" = "mpa",
                                        "Large Marine Ecosystems (LME)" = "lme",
                                        "Longhurst provinces" = "longhurst",
                                        "Marine ecoregions of the world (MEOW)" = "meow")),

      # Action button to update plots
      actionButton("update_plot", "Plot",
                   class = "btn-primary")

    ),

    mainPanel(
      h3("North Atlantic Map"),
      plotOutput("natl_plot", height = "500px")#,

      # br(),
      # h4("Data Summary"),
      # verbatimTextOutput("data_summary")
    )
  )
)


# Server ------------------------------------------------------------------

server <- function(input, output, session) {

  # reactive expression for climate layers
  load_climate <- eventReactive(input$update_plot, {

    if(input$climate_layers != "none") {

      # can only choose one climate layer
      climate_layers <- here("Data", "Shiny_Data", "climate_layers.tif") %>%
        rast()

    }

  }, ignoreNULL = FALSE)

  # reactive expression for climate-smart areas
  load_cs_areas <- eventReactive(input$update_plot, {

    # Default values
    subs_refugia <- NULL
    subs_risk <- NULL
    subs_hotspots <- NULL

    if("climate_refugia" %in% input$climate_smart_areas) {

      # load climate refugia shapefile
      refugia <- here("Data", "Shiny_Data", "climate_refugia.tif") %>%
        rast()

      # subset depending on inputs
      subs_refugia <- refugia %>%
        subset(paste0(input$thresholds, "_", input$scenario_climate_smart))

      names(subs_refugia) <- "climate_refugia"

    }

    if("high_risk" %in% input$climate_smart_areas) {

      # load climate risk areas shapefile
      risk <- here("Data", "Shiny_Data", "high_risk.tif") %>%
        rast()

      # subset depending on inputs
      subs_risk <- risk %>%
        subset(paste0(input$thresholds, "_", input$scenario_climate_smart))

      names(subs_risk) <- "high_risk"

    }

    # TODO: if(input$climate_smart_areas == "adaptation_hotspots")

    # combine all layers into one output
    out <- c(names(subs_refugia), names(subs_risk), names(subs_hotspots))

    cs <- list(subs_refugia, subs_risk, subs_hotspots) %>%
      discard(is.null) %>%
      reduce(c)

    names(cs) <- out # make sure to retain names

    return(cs)

  }, ignoreNULL = FALSE)


  output$natl_plot <- renderPlot({

    gg <- ggplot() # Make default plot

    if(!is.null(input$climate_smart_areas)) {
      climate_smart_areas <- load_cs_areas() # load climate-smart areas
    }

    if(!is.null(input$climate_layers)) {
      climate_layers <- load_climate() # load climate layers
    }

    if("none" != input$climate_layers) {

      climate_data <- climate_layers %>%
        subset(paste0(input$climate_layers, "_", input$scenario_climate_layers))

      names(climate_data) <- "climate"

      gg <- gg +
        new_scale_fill() +
        new_scale_color() +
        geom_spatraster(data = climate_data, aes(fill = climate), alpha = 0.7)

      if("tos" == input$climate_layers) {
        pal <- rev(brewer.pal(9, "RdYlBu"))
      }

      if("o2os" == input$climate_layers) {
        pal <- rev(brewer.pal(9, "PuBu"))
      }

      if("phos" == input$climate_layers) {
        pal <- rev(brewer.pal(9, "RdPu"))
      }

      if("intpp" == input$climate_layers) {
        pal <- rev(brewer.pal(9, "GnBu"))
      }

      if("MHW" == input$climate_layers) {
        pal <- brewer.pal(9, "Reds")
      }

      if("velocity" == input$climate_layers) {
        pal <- rev(brewer.pal(9, "RdBu"))
      }

      gg <- gg +
        scale_fill_continuous(palette = pal,
                              na.value = "transparent")


    }

    if("climate_refugia" %in% input$climate_smart_areas) {

      refugia <- climate_smart_areas %>%
        subset("climate_refugia") %>%
        mutate(climate_refugia = ifelse(climate_refugia == 1, yes = "Climate Refugia", no = NA)) %>%
        as.polygons(aggregate = TRUE, na.rm = TRUE)

      gg <- gg +
        new_scale_fill() +
        new_scale_color() +
        geom_sf(data = refugia, aes(fill = climate_refugia, color = climate_refugia), na.rm = TRUE, alpha = 0.7) +
        scale_fill_manual(values = c("Climate Refugia" = "#405f73"),
                          aesthetics = c("fill", "color"),
                          na.value = NA)
    }

    if("high_risk" %in% input$climate_smart_areas) {

      risk <- climate_smart_areas %>%
        subset("high_risk") %>%
        mutate(high_risk = ifelse(high_risk == 1, yes = "High Climate Risk Areas", no = NA)) %>%
        as.polygons(aggregate = TRUE, na.rm = TRUE)

      gg <- gg +
        new_scale_fill() +
        new_scale_color() +
        geom_sf(data = risk, aes(fill = high_risk, color = high_risk), na.rm = TRUE, alpha = 0.7) +
        scale_fill_manual(values = c("High Climate Risk Areas" = "#f06060"),
                          aesthetics = c("fill", "color"),
                          na.value = NA)

    }

    gg +
      geom_sf(data = land, fill = "grey64", color = "black") +
      coord_sf(xlim = natl_boundaries$xlim, ylim = natl_boundaries$ylim) +
      theme_bw() +
      theme(legend.title = element_blank())
  }) %>%
    bindEvent(input$update_plot)

  # # Reactive expression for filtered data
  # filtered_data <- reactive({
  #   climate_data %>%
  #     filter(model %in% input$models,
  #            scenario == input$scenario,
  #            year >= input$year_range[1],
  #            year <= input$year_range[2])
  # })
  #
  # # Main climate plot
  # output$climate_plot <- renderPlot({
  #   data <- filtered_data()
  #
  #   if (nrow(data) == 0) {
  #     return(ggplot() +
  #              annotate("text", x = 0.5, y = 0.5,
  #                       label = "No data available for selected filters") +
  #              theme_void())
  #   }
  #
  #   ggplot(data, aes(x = year, y = mean_tos, colour = model)) +
  #     geom_line(linewidth = 1) +
  #     geom_point(size = 1.5, alpha = 0.7) +
  #     labs(title = paste("Mean Sea Surface Temperature -", input$scenario, "Scenario"),
  #          x = "Year",
  #          y = "Mean Temperature (°C)",
  #          colour = "Climate Model") +
  #     theme_minimal() +
  #     theme(legend.position = "bottom",
  #           plot.title = element_text(size = 14, hjust = 0.5))
  # })
  #
  # # Simple data summary
  # output$data_summary <- renderPrint({
  #   data <- filtered_data()
  #
  #   if (nrow(data) == 0) {
  #     return("No data available for selected filters")
  #   }
  #
  #   cat("Data Points:", nrow(data), "\n")
  #   cat("Models:", length(unique(data$model)), "\n")
  #   cat("Year Range:", min(data$year), "-", max(data$year), "\n")
  #   cat("Temperature Range:", round(min(data$mean_tos), 2), "°C to", round(max(data$mean_tos), 2), "°C\n")
  # })
}

shinyApp(ui = ui, server = server)
