# Description: This function creates a climate layer by selecting the most climate-smart areas in the entire planning region
# Adapted from: https://github.com/SnBuenafe/ClimateSmart_SPFramework/blob/master/HelperFunctions/fFeature_CSapproach.R
# Written by: Tin Buenafe (k.buenafe@uq.edu.au)
# Last modified: 4/08/2026

# Important changes:
# - removed `featuresDF` because not doing any spatial prioritization
# - made the function `terra`-friendly
# - changed metricDF (to metric) from data.frame input to raster

# load trial metric
# velocity
metric <- here("Data", "Processed", "Ensemble", "tos_ensemble_ssp370_velocity.tif") %>%
  rast() %>%
  subset("voccMag")

metric <- crop(metric, natl, mask = TRUE)


percentile <- 30
direction <- -1


fFeature_CSapproach <- function(percentile, # cut-off threshold for determining whether an area is a climate priority area or not. Note that the percentile here is the lower limit of the threshold
                                metric, # climate metric data.frame with 'metric' as the column name of the metric values per planning unit. This should also have a column for the cellID
                                direction # If direction = 1, metric values are from low (least climate-smart) to high (most climate-smart). If direction = -1, metric values are from high (least climate-smart) to low (most climate-smart)
) {

  names(metric) <- "metric" # change name of layer to `metric` for consistency

  prct <- percentile/100
  qntl <- global(metric, function(i) quantile(i, prct, na.rm = TRUE)) %>% pull()
  if(direction == 1) {
    print("Higher values mean more climate-smart areas.")
    df <- metric %>%
      dplyr::mutate(climate_layer = ifelse(metric >= qntl, yes = 1, no = 0)) # Create the climate layer
  } else if(direction == -1) {
    print("Lower values mean more climate-smart areas.")
    df <- metric %>%
      dplyr::mutate(climate_layer = ifelse(metric <= qntl, yes = 1, no = 0)) # Create the climate layer
  } else {
    if(i == 1) {
      print("Please enter a valid direction: either 1 or -1.")
    }
  }

  return(df)
}
