# GloNoMo - Global status, trends, drivers and impacts of non-native plant species in mountain ecosystems

# MIREN survey data exploration 

# script by Jonathan von Oppen  //  jonathan.vonoppen@unibas.ch
# last updated 06 Jul 2026

pacman::p_load(tidyverse)


# load road survey species data
roads_species_data <- readr::read_tsv(
  file.path("data", "MIRENroads_surveys_2026", "raw", "species_data", "GloNoMo_MIRENroads_2026_species_data_260912a.csv")
  , locale = readr::locale(encoding = "UTF-16LE")
)

# get no. unique species
roads_species_data %>% 
  dplyr::pull(taxon_orig) %>% 
  dplyr::n_distinct()


# load releve metadata
roads_releve_data <- readr::read_tsv(
  file.path("data", "MIRENroads_surveys_2026", "raw", "metadata", "GloNoMo_MIRENroads_2026_releve_data_260912.csv")
  , locale = readr::locale(encoding = "UTF-16LE")
)

# check top rows
roads_releve_data %>% 
  dplyr::slice_head(n = 5)


# load plot boundary points layer
roads_plot_points_op <- sf::read_sf(
  file.path("data", "MIRENroads_surveys_2026", "raw", "location_data", "ofenpass", "measured_points_ofenpass_260810.gpkg")
)
roads_plot_points_fp <- sf::read_sf(
  file.path("data", "MIRENroads_surveys_2026", "raw", "location_data", "fluelapass", "measured_points_fluela_260807.gpkg")
)
roads_plot_points_sp <- sf::read_sf(
  file.path("data", "MIRENroads_surveys_2026", "raw", "location_data", "umbrail_stelvio", "measured_points_umbrail_stelvio_260827.gpkg")
)
