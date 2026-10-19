# GloNoMo - Global status, trends, drivers and impacts of non-native plant species in mountain ecosystems

# Data integration 

# script by Jonathan von Oppen  //  jonathan.vonoppen@unibas.ch
# last updated 10 Mar 2026


# [0] Dependencies ----
pacman::p_load(
  tidyverse
)

# Ecology group functions
source(file.path("P:", "common", "scripts", "EcologyGroup_functions_library.R"))

# specific read function to account for special characters, decimal , and . grouping mark in GLORIA files:
read_gloria_file <- function(file) {
  readr::read_delim(file = file,
                    , delim = ";"
                    , locale = locale(decimal_mark = ",",
                                      grouping_mark = ".",
                                      encoding = "latin1"
                    ))
}

# Directories
data_dir <- file.path("data")
miren_data_dir <- file.path(data_dir, "external", "MIREN")
gloria_data_dir <- file.path(data_dir, "external", "GLORIA", "glonomo_export_eu_16042026")


# [1] Load data ----

## (a) plot data ----

### MIREN ----

#### >> roads ----
miren_road_species <- readr::read_csv(file.path(miren_data_dir, "MIREN_road_survey_(2007-2023)_zen_v3_002507.csv"))

#### >> trails ----
miren_trail_plot_metadata <- readxl::read_xlsx(file.path(miren_data_dir, "MIREN_trail_data_final.xlsx")
                                               , na = c("", "NA"))


### GLORIA ----

# plot metadata
gloria_plot_metadata <- readr::read_delim(file.path(gloria_data_dir, "fld_plot_16042026.csv"))

# plot cover data
gloria_plot_cover <- readr::read_delim(file.path(gloria_data_dir, "fld_plot_protocols_16042026.csv"))

# additional plot-level data
gloria_plot_data_add <- readr::read_delim(file.path(gloria_data_dir, "fld_plot_additional_infos_16042026.csv"))

# species data
gloria_species <- readr::read_delim(file.path(gloria_data_dir, "fld_plot_species_170426.csv")) %>% 
  # correct one erroneous species ID
  tidylog::mutate(species_id = case_when(species_id == 390 ~ 17887
                                         , TRUE ~ species_id))

# species reference list
gloria_species_reference <- readr::read_delim(file.path(gloria_data_dir, "lut_species_170426.csv"))

# plot-level topologies
gloria_plot_topologies <- readr::read_delim(file.path(gloria_data_dir, "fld_plot_topologies_16042026.csv"))

# summit-level data
gloria_summit_data <- readr::read_delim(file.path(gloria_data_dir, "fld_summit_170426.csv"))


## (b) reference data ----

database_dir <- file.path("P:", "common", "data", "Databases")

### geographical ----
countries <- rnaturalearthhires::countries10 %>% 
  dplyr::select(NAME_EN, CONTINENT, geometry) %>% 
  sf::st_make_valid()
countries_europe <- countries %>% 
  dplyr::filter(CONTINENT == "Europe" | NAME_EN == "Greenland")

### WCVP ----
wcvp_species <- readr::read_delim(file.path(database_dir, "WCVP", "wcvp_names.csv")) %>% 
  tidylog::filter(taxon_status %in% c("Accepted", "Synonym")) %>% 
  dplyr::mutate(taxon_name_long = paste0(taxon_name, " ", taxon_authors))

wcvp_distribution <- readr::read_delim(file.path(database_dir, "WCVP", "wcvp_distribution.csv")
                                       , delim = "|")

### TDWG ----
tdwg_l3 <- sf::read_sf(file.path("P:", "common", "data", "GISData", "ecological_boundaries", "ecological_regions", "TDWG_Geographical_scheme_Global", "level3", "level3.shp")) %>% 
  sf::st_make_valid()

### GloNAF ----

### WFO taxonomy ----
WorldFlora::WFO.remember(WFO.file = "P:/user/jonathan_vonoppen/projects/RangeShifts/analysis/taxonomic_name_files/classification.csv")


# [2] Prepare data ----

## MIREN ----


## GLORIA ----

### >> species x locations for BIEN pipeline ----
gnm_gloria_species_locations <- gloria_species %>% 
  # limit species to vascular 
  tidylog::left_join(gloria_species_reference
                     , by = c("species_id" = "id")) %>% 
  tidylog::mutate(species_name = dplyr::case_when(species_id == 17887 ~ "Festuca woronowii Hack."
                                                  , TRUE ~ species_name),
                  species_name_short = dplyr::case_when(species_id == 17887 ~ "Festuca woronowii"
                                                        , TRUE ~ species_name_short),
                  species_rank = dplyr::case_when(species_id == 17887 ~ "species"
                                                        , TRUE ~ species_rank),
                  family = dplyr::case_when(species_id == 17887 ~ "Poaceae"
                                                        , TRUE ~ family),
                  genus = dplyr::case_when(species_id == 17887 ~ "Festuca"
                                                        , TRUE ~ genus),
                  species = dplyr::case_when(species_id == 17887 ~ "woronowii"
                                                        , TRUE ~ species),
  ) %>% 
  # add summit points
  pipeMessage("Adding summit coordinates ...") %>% 
  tidylog::left_join(gloria_summit_data %>% 
                       dplyr::select(region, summit, latitude_summit = latitude, longitude_summit = longitude)
                     , by = c("region", "summit"))

# save for harmonisation pipeline
gnm_gloria_species_locations %>% 
  tidylog::select(id:species_id,
                  species_name:longitude_summit) %>% 
  readr::write_csv(file = file.path("P:", "projects", "GloNoMo", "data", "processed", "GLORIA", "260427_gloria_eu_species_locations_forHarmonisation.csv"))


### >> locations ----
gnm_gloria_locations <- gloria_plot_metadata %>% 
  tidylog::left_join(gloria_summit_data %>% 
                       dplyr::select(-c(id,
                                        in_glonomo_eu))
                     , by = c("region", "summit")) %>% 
  sf::st_as_sf(coords = c("longitude", "latitude"), crs = "epsg:4326") %>% 
  sf::st_join(countries) %>% 
  dplyr::rename(summit_altitude = altitude,
                country = NAME_EN) %>% 
  dplyr::relocate(country, .after = "summit_name") %>% 
  # add approximate plot-level elevation
  tidylog::mutate(plot_elevation_approx = dplyr::case_when(
    stringr::str_detect(plot, "[NESW]05") ~ summit_altitude - 2.5,  # 2.5m below summit as middle point to 5-m lower boundary
    stringr::str_detect(plot, "[NESW]10") ~ summit_altitude - 5,  # 5m below summit as middle point to 10-m lower boundary
    stringr::str_detect(plot, "^[NESW13]+$") ~ summit_altitude - 5  # ca 5m below summit (though in practice slightly higher up. See protocol.)
    , TRUE ~ NA_real_
  )) #%>% 
  # add plot centre coordinates
  #TODO

### >> species ----

# approach 1: original taxonomy of GLORIA / WCVP
gnm_gloria_species <- gloria_species %>% 
  # limit species to vascular 
  tidylog::left_join(gloria_species_reference
                     , by = c("species_code" = "id")) %>% 
  tidylog::filter(plant_type == "V") %>% 
  # add summit points
  pipeMessage("Adding summit coordinates ...") %>% 
  tidylog::left_join(gnm_gloria_locations %>% 
                       dplyr::select(region, summit, plot, geometry)
                     , by = c("region", "summit", "plot")) %>% 
  sf::st_as_sf() %>% 
  sf::st_make_valid() %>% 
  # add botanical regions
  pipeMessage("Adding TDWG botanical regions ...") %>% 
  sf::st_join(tdwg_l3 %>% 
                dplyr::select(area_code_l3 = LEVEL3_COD, geometry)) %>% 
  # add WCVP species codes
  pipeMessage("Adding WCVP species codes ...") %>% 
  tidylog::left_join(wcvp_species %>% 
                       dplyr::select(taxon_name_long, plant_name_id)
                     , by = c("species_name" = "taxon_name_long")) %>% # TODO optimise matching - GBIF codes for WCVP?
  # add WCVP nativeness status
  pipeMessage("Adding *introduced* column ...") %>% 
  tidylog::left_join(wcvp_distribution %>% 
                       dplyr::select(plant_name_id, area_code_l3, introduced)
                     , by = c("plant_name_id", "area_code_l3")) %>% 
  # amend nativeness status for missing cases
  tidylog::mutate(introduced = dplyr::case_when(
    # if introduced is missing because plant_name_id is missing but incl in distributions table, 
      # set introduced to 1 (= missing because not recorded)
    is.na(introduced) 
      & !is.na(plant_name_id) 
      & plant_name_id %in% unique(wcvp_distribution$plant_name_id) ~ 1
    , TRUE ~ introduced))

# approach 2: harmonise both GLORIA and WCVP taxonomic names based on WFO before joining
gloria_species_wfo <- gloria_species %>% 
  # limit species to vascular 
  tidylog::left_join(gloria_species_reference
                     , by = c("species_code" = "id")) %>% 
  tidylog::filter(plant_type == "V") %>% 
  # add summit points
  pipeMessage("Adding summit coordinates ...") %>% 
  tidylog::left_join(gnm_gloria_locations %>% 
                       dplyr::select(region, summit, plot, geometry)
                     , by = c("region", "summit", "plot")) %>% 
  sf::st_as_sf() %>% 
  sf::st_make_valid() %>% 
  # add botanical regions
  pipeMessage("Adding TDWG botanical regions ...") %>% 
  sf::st_join(tdwg_l3 %>% 
                dplyr::select(area_code_l3 = LEVEL3_COD, geometry)) %>% 
  sf::st_drop_geometry()

  # add WFO matched data
gloria_species_wfo <- gloria_species_wfo %>% 
  dplyr::select(species_name) %>% 
  tidylog::distinct() %>% 
  WorldFlora::WFO.match(spec.data = .,
                        WFO.data = WFO.data,
                        spec.name = "species_name")

wcvp_species_wfo <- wcvp_species %>% 
  dplyr::select(taxon_name_long, plant_name_id) %>% 
  tidylog::distinct() %>% 
  WorldFlora::WFO.match(spec.data = .,
                        WFO.data = WFO.data,
                        spec.name = "taxon_name_long")
