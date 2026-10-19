# GloNoMo - Global status, trends, drivers and impacts of non-native plant species in mountain ecosystems

# Fieldwork preparation: converting output layers to ASCII-readable format

# script by Jonathan von Oppen  //  jonathan.vonoppen@unibas.ch
# last updated 17 Jun 2026


# [0] Dependencies ----
pacman::p_load(
  sf,
  tidyverse
)

# Ecology group functions
source(file.path("P:", "common", "scripts", "EcologyGroup_functions_library.R"))

data_dir <- file.path("data")
miren_planning_dir <- file.path(data_dir, "fieldwork_planning", "MIREN_sites_SNP+")
input_data_dir <- file.path(miren_planning_dir, "input_data")
output_data_dir <- file.path(miren_planning_dir, "output_target_sites")
qfield_cloud_out_dir <- file.path("fieldwork", "MIREN_roads_2026", "QField_projects")


# [1] Load and save layers to gpkg format ----

load_save_as_gpkg <- function(layer
                              , target_road
                              , out_dir = qfield_cloud_out_dir
                              , out_driver = "gpkg"
                              , out_name = "short"){
  
  target_road <- tolower(target_road)
  
  # Flüela W: set parameters
  if((target_road %in% c("flüela_w", "flüela", "fluela", "fluela_w"))){
    target_road <- "flüela_w"
    layer_dir <- file.path(output_data_dir, "Flüela_W")
    gpkg_out_dir <- file.path(out_dir, "Fluela_GloNoMo_MIREN_2026")
  }
  
  # Ofenpass: set parameters
  if((target_road %in% c("ofenpass", "pass dal fuorn"))){
    target_road <- "ofenpass"
    layer_dir <- file.path(output_data_dir, "Ofenpass")
    gpkg_out_dir <- file.path(out_dir, "Ofenpass_GloNoMo_MIREN_2026")
  }
  
  # Umbrail/Stelvio: set parameters
  if((target_road %in% c("umbrail", "stelvio", "umbrail_stelvio", "umbrail/stelvio"))){
    target_road <- "umbrail_stelvio"
    layer_dir <- file.path(output_data_dir, "Umbrail_Stelvio")
    gpkg_out_dir <- file.path(out_dir, "Umbrail_Stelvio_GloNoMo_MIREN_2026")
  }
  
  if(!dir.exists(gpkg_out_dir)) dir.create(gpkg_out_dir)
  
  # Road files
  if(layer == "road") {
    file_name <- paste0(target_road, "_road_osm_2056.shp")
    layer_file <- file.path(input_data_dir, file_name)
    if(out_name == "short") out_file_name <- "road"
  }
  
  # Site polygon files
  if(layer == "polygons") {
    file_name <- paste0("GloNoMo_MIREN_potential_sampling_areas_", target_road, "_revised.shp")
    if(target_road == "ofenpass") file_name <- "GloNoMo_ofenpass_potential_sampling_areas_corrected.shp"
    layer_file <- file.path(layer_dir, file_name)
    if(out_name == "short") out_file_name <- "site_polygons"
  }
  
  # Plot polygon files (no permission excluded)
  if(layer == "plots_permission") {
    file_name <- paste0("GloNoMo_MIREN_target_plot_polygons_", target_road, "_noPermissionExcluded.shp")
    layer_file <- file.path(layer_dir, file_name)
    if(out_name == "short") out_file_name <- "plots_permission"
  }
  
  # Plot point files
  if(layer == "points") {
    file_name <- paste0("GloNoMo_MIREN_target_plot_points_", target_road, ".shp")
    if(target_road == "ofenpass") file_name <- "GloNoMo_ofenpass_points_corrected.shp"
    layer_file <- file.path(layer_dir, file_name)
    if(out_name == "short") out_file_name <- "target_points"
  }
  
  # Plot polygon files
  if(layer == "plots_all") {
    file_name <- paste0("GloNoMo_MIREN_target_plot_polygons_", target_road, ".shp")
    layer_file <- file.path(layer_dir, file_name)
    if(out_name == "short") out_file_name <- "plots_all"
  }
  
  # Excluded properties files
  if(layer == "properties") {
    file_name <- paste0("GloNoMo_MIREN_", target_road, "_properties_noPermission.shp")
    layer_file <- file.path(layer_dir, file_name)
    if(out_name == "short") out_file_name <- "properties_noPermisison"
  }
  
  # Construction site files
  if(layer == "construction") {
    file_name <- paste0("GloNoMo_MIREN_", target_road, "_constructionSites2026.shp")
    layer_file <- file.path(layer_dir, file_name)
    if(out_name == "short") out_file_name <- "construction_sites"
  }
  
  # load shp
  layer_shp <- sf::read_sf(dsn = layer_file
                           , quiet = TRUE)
  
  # write gpkg
  out_file_path <- {
    if(out_name == "long") 
      stringr::str_replace(file.path(gpkg_out_dir, file_name)
                           , "\\.shp$"
                           , paste0(".", out_driver))
    else if(out_name == "short")
      file.path(gpkg_out_dir, paste0(out_file_name, ".", out_driver))
  } %>% 
    stringr::str_replace("ü", "u")
  
  if(!file.exists(out_file_path)){
    sf::st_write(obj = layer_shp
                 , dsn = out_file_path
                 , driver = out_driver
                 , quiet = TRUE) 
  
    cat(paste0("Wrote ", stringr::str_to_title(target_road), " ", layer, " layer.\n"))
  }
  
  return(invisible(TRUE))
}

# perform conversion
tidyr::crossing(
  layer = c("road", "polygons", "plots_permission", "points", "plots_all", "properties", "construction"),
  target_road = c("Flüela_W", "Ofenpass", "Umbrail_Stelvio")
) %>%
  purrr::pmap(~ load_save_as_gpkg(layer = ..1,
                                  target_road = ..2,
                                  out_dir = qfield_cloud_out_dir,
                                  out_name = "short")
  )
