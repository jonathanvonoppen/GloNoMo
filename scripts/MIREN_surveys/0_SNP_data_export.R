# GloNoMo - Global status, trends, drivers and impacts of non-native plant species in mountain ecosystems

# Data cleaning for SNP 

# script by Jonathan von Oppen  //  jonathan.vonoppen@unibas.ch
# last updated 02 Aug 2026

pacman::p_load(sf,
               dplyr)


# load Ofenpass points
op_points_dir <- "P:/projects/GloNoMo/data/fieldwork_backup/MIREN_SNP+/ofenpass/gnss_points"
op_points_1 <- sf::st_read(file.path(op_points_dir, "measured_points_ofenpass_wo_latlon.gpkg"))
op_points_2 <- sf::st_read(file.path(op_points_dir, "measured_points_ofenpass_260709.gpkg"))

# combine point layers
op_points <- dplyr::bind_rows(op_points_1, op_points_2) %>% 
  dplyr::arrange(site_id, point_id)

# load SNP boundary
pa_shp_path <- "P:/projects/MAPLe_vonOppen/field_monitoring/data/01_setup_data/extents_boundaries/schutzgebiete-paerke_nationaler_bedeutung_2056"
pa_shp_file <- file.path(snp_shp_path, "N2024_Revision_ParkPerimeter_20231012.shp")
snp_shp <- sf::st_read(snp_shp_file) %>% 
  dplyr::filter(Name == "Schweizerischer Nationalpark") %>% 
  sf::st_transform("epsg:4326")

# filter points & select columns
op_points_snp <- op_points %>% 
  dplyr::select(-position) %>% 
  sf::st_filter(snp_shp)

# export
op_points_snp_outfile <- file.path("P:", "projects", "GloNoMo", "data", "MIRENroads_surveys_2026", "260803_miren_road_points_unibas_snp.shp")
sf::st_write(op_points_snp
             , dsn = op_points_snp_outfile)
