# Zipping Shiny App files for Jase

zip(zipfile = file.path("Metadata", 'ShinyApp_Data'), files = c(file.path("Data", "Shiny_Data"), file.path("Data", "Climate-smart_Areas"), file.path("Data", "Processed", "Ensemble_Median"),
                                                            file.path("Data", "Processed", "Raw_Metrics", "ACM"),
                                                          file.path("Data", "global_land.rds"),
                                                        file.path("Data", "global_raster.tif"),
                                                      file.path("Data", "natl_raster.tif")))