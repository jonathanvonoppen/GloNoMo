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

read_mrdb <- function(
    datasets = NULL,
    path,
    filename_pattern = "Final_Dataset_standardized_"
) {
  # # test
  # datasets <- c("DisequAlp", "SoilVegVaud")
  # path <- mrdb_data_dir
  # filename_pattern <- "Final_Dataset_standardized_"
  
  # list files
  mrdb_files <- list.files(path = path
                           , pattern = filename_pattern
                           , full.names = TRUE)
  
  if(length(mrdb_files) == 0L) 
    stop(paste0("Cannot find any files matching the specified ´filename_pattern´ `", filename_pattern,
                "` at ´path´ `", path, "`. Double-check the arguments provided."))
  
  # load files
  mrdb_data <- purrr::map(mrdb_files
                          , ~ readr::read_rds(.x)
  ) %>% 
    purrr::list_rbind() %>% 
    tibble::as_tibble() %>% 
    {if (!is.null(datasets)) 
      dplyr::filter(.
                    , stringr::str_detect(Dataset_name
                                          , paste(datasets
                                                  , collapse = "|")))
     else .
    }
  
  return(mrdb_data)
}

# Directories
data_dir <- file.path("data")
miren_data_dir <- file.path(data_dir, "external", "MIREN", "raw")
gloria_data_dir <- file.path(data_dir, "external", "GLORIA", "glonomo_export_eu_16042026")
mrdb_data_dir <- file.path("P:", "user", "jonathan_vonoppen", "projects", "RangeShifts", "data", "final")


# [1] Load data ----

## (a) plot data ----

### MIREN ----

#### >> roads ----

##### \ species data ----

miren_road_species <- readr::read_csv(file.path(miren_data_dir, "MIREN_road_survey_(2007-2023)_zen_v3_002507.csv"))


##### \ metadata ----

# make dataset overview
miren_road_metadata <- miren_road_species %>% 
  dplyr::rename_with(.cols = dplyr::everything(), 
                     .fn = tolower) %>% 
  dplyr::mutate(
    year_range_region = ifelse(length(unique(year)) == 1
                               , as.character(year)
                               , paste0(min(year), " - ", max(year)))
    , .by = region
  ) %>% 
  dplyr::distinct(region
                  , .keep_all = TRUE) %>% 
  dplyr::mutate(
    country = extract_country_info(.
                                   , code = "ADMIN"),
    country = stringr::str_replace(country, "United States of America", "USA"),
    country_region = paste0(country, "_", region),
    dataset_origin = "MIREN road",
    owner_name = "Sylvia Haider",
    contact_email = "sylvia.haider@leuphana.de",
    date_added = "2026-03-16"
  ) %>% 
  dplyr::select(dataset_name = country_region,
                dataset_origin,
                year_range = year_range_region,
                owner_name,
                contact_email,
                date_added)


#### >> trails ----

##### \ species data ----

## global dataset
miren_trail_species <- readxl::read_xlsx(file.path(miren_data_dir, "MIREN_trail_survey_data_harmonized.xlsx")
                                         , sheet = "Data"
                                         , na = c("", "NA")) %>% 
  # filter out Tenerife (ESL) region (newer version added below)
  tidylog::filter(
    !Region == "ESL"
  )

## Tenerife (ESL) dataset
miren_trail_esl_species_metadata <- readxl::read_xlsx(file.path(miren_data_dir, "MIREN_ESL_TrailSurvey2025_updated_and_resubmitted_17.12.2026.xlsx")
                                                  , sheet = "Species"
                                                  , range = "A1:E275")
miren_trail_esl_species <- readxl::read_xlsx(file.path(miren_data_dir, "MIREN_ESL_TrailSurvey2025_updated_and_resubmitted_17.12.2026.xlsx")
                                             , sheet = "2025 data"
                                             , na = "") %>% 
  # add status and family columns
  tidylog::left_join(
    miren_trail_esl_species_metadata %>% dplyr::select(SpeciesName, Status, Family)
    , by = "SpeciesName"
  ) %>% 
  tidylog::mutate(
    Country = "Spain",
    Transect = stringr::str_remove(Transect, "^0"),
    Transectcode = paste(Region, Trail, Transect, Plot, sep = "."),
    SpeciesNameBasedonRegion = SpeciesName,
    Presence = 1,
    Cover = `Cover 2025`,
    Abundance = `Abundance 2025`
  ) %>% 
  dplyr::select(Country,
                Region,
                Trail,
                Transect,
                Plot,
                Transectcode,
                SpeciesNameBasedonRegion,
                Presence,
                Cover,
                Abundance,
                Status,
                Family)


## Berchtesgaden dataset
miren_trail_bg_species_metadata <- readxl::read_xlsx(file.path(miren_data_dir, "MIREN_DE-BG_TrailSurvey2026_data_submitted_23_11_2026.xlsx")
                                                  , sheet = "Species list plants")
miren_trail_bg_species <- readxl::read_xlsx(file.path(miren_data_dir, "MIREN_DE-BG_TrailSurvey2026_data_submitted_23_11_2026.xlsx")
                                             , sheet = "2026 data plants"
                                             , na = c("", "NA")) %>% 
  # add status and family columns
  tidylog::left_join(
    miren_trail_bg_species_metadata %>% dplyr::select(SpeciesName, Status, Family)
    , by = "SpeciesName"
  ) %>% 
  tidylog::mutate(
    Country = "Germany",
    Transect = stringr::str_remove(Transect, "^0"),
    Transectcode = paste(Region, Trail, Transect, Plot, sep = "."),
    SpeciesNameBasedonRegion = SpeciesName,
    Presence = 1,
    Cover = `Cover 2026`,
    Abundance = `Abundance 2026`,
    Family = dplyr::replace_when(
      Family
      , is.na(Family) & stringr::str_detect(SpeciesName, "Alchemilla") ~ "Rosaceae"
      , is.na(Family) & stringr::str_detect(SpeciesName, "Astera") ~ "Rosaceae"
    )
  ) %>% 
  dplyr::select(Country,
                Region,
                Trail,
                Transect,
                Plot,
                Transectcode,
                SpeciesNameBasedonRegion,
                Presence,
                Cover,
                Abundance,
                Status,
                Family)

## combine all
miren_trail_species_all <- dplyr::bind_rows(
  miren_trail_species,
  miren_trail_esl_species,
  miren_trail_bg_species
)

# save
readr::write_csv(
  miren_trail_species_all
  , file = file.path(miren_data_dir, "..", "MIREN_trail_species_data_allRegions.csv")
)
  

##### \ metadata ----

miren_trail_plot_metadata <- readxl::read_xlsx(file.path(miren_data_dir, "MIREN_trail_survey_data_harmonized.xlsx")
                                               , sheet = "Metadata"
                                               , na = c("", "NA"))

## Tenerife (ESL) dataset
miren_trail_esl_metadata <- readxl::read_xlsx(file.path(miren_data_dir, "MIREN_ESL_TrailSurvey2025_updated_and_resubmitted_17.12.2026.xlsx")
                                             , sheet = "TransectAndPlotInformation"
                                             , range = "A1:AB121"
                                             , na = c("", "NA")) %>% 
  dplyr::mutate(
    dplyr::across(
      .cols = c("Latitude", "Longitude")
      , .fn = ~ .x %>% stringr::str_remove("\\°$") %>% as.numeric()
    ),
    Country = "Spain",
    Year = 2025
  ) %>% 
  dplyr::select(Country,
                Region,
                Trail = Road,
                Transect,
                Year,
                Elevation,
                Latitude,
                Longitude)

## Berchtesgaden dataset
miren_trail_bg_metadata <- readxl::read_xlsx(file.path(miren_data_dir, "MIREN_DE-BG_TrailSurvey2026_data_submitted_23_11_2026.xlsx")
                                             , sheet = "TransectAndPlotInformation"
                                             , range = "A1:Z41"
                                             , na = c("", "NA")) %>% 
  dplyr::mutate(
    dplyr::across(
      .cols = c("Latitude", "Longitude")
      , .fn = ~ .x %>% stringr::str_remove("\\°$") %>% as.numeric()
    ),
    Country = "Germany",
    Year = 2026
  ) %>% 
  dplyr::select(Country,
                Region,
                Trail,
                Transect,
                Year,
                Elevation = `Elevation (DEM)`,
                Latitude,
                Longitude)

## combine all
miren_trail_metadata_all <- dplyr::bind_rows(
  miren_trail_plot_metadata,
  miren_trail_esl_metadata,
  miren_trail_bg_metadata
)


# make dataset overview
miren_trail_metadata_regions <- miren_trail_metadata_all %>% 
  dplyr::rename_with(.cols = dplyr::everything(), 
                     .fn = tolower) %>% 
  {if(!"year" %in% colnames(.)) 
    dplyr::mutate(.,
      year_range_region = NA_character_
    )
    else 
      dplyr::mutate(.,
        year_range_region = ifelse(length(unique(year)) == 1
                                   , as.character(year)
                                   , paste0(min(year), " - ", max(year)))
        , .by = region
      )
  } %>% 
  dplyr::distinct(region
                  , .keep_all = TRUE) %>% 
  dplyr::mutate(country_region = paste0(country, "_", region),
    dataset_origin = "MIREN trails",
    owner_name = dplyr::case_when(
      region %in% c("ESL", "DE") ~ "Anke Jentsch"
      , TRUE ~ "Agustina Barros"
    ),
    contact_email = dplyr::case_when(
      region %in% c("ESL", "DE") ~ "anke.jentsch@uni-bayreuth.de"
      , TRUE ~ "anaagustinabarros@gmail.com"
    ),
    date_added = dplyr::case_when(
      region == "DE" ~ "2026-11-23",
      region == "ESL" ~ "2026-12-19"
      , TRUE ~ "2026-12-02"
    )
  ) %>% 
  dplyr::select(dataset_name = country_region,
                dataset_origin,
                year_range = year_range_region,
                owner_name,
                contact_email,
                date_added)


### GLORIA ----

# plot metadata
gloria_plot_metadata <- readr::read_delim(file.path(gloria_data_dir, "fld_plot_16042026.csv"))

  # summarise year range per region
  gloria_region_year_ranges <- gloria_plot_metadata %>% 
    dplyr::summarise(
      year_range = ifelse(length(unique(lubridate::year(date_survey))) == 1
                          , as.character(lubridate::year(date_survey))
                          , paste0(min(lubridate::year(date_survey), na.rm = TRUE)
                                   , " - "
                                   , max(lubridate::year(date_survey), na.rm = TRUE)))
      , .by = region
    )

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



# make dataset overview
gloria_metadata <- gloria_summit_data %>% 
  dplyr::distinct(region
                  , .keep_all = TRUE) %>% 
  dplyr::mutate(
    country = extract_country_info(.
                                   , code = "ISO_A2_EH"),
    country_region = paste0(country, "-", region),
    dataset_origin = "GLORIA",
    owner_name = "Harald Pauli",
    contact_email = "harald.pauli@oeaw.ac.at",
    date_added = "2026-04-27"
  ) %>% 
  dplyr::left_join(gloria_region_year_ranges
                   , by = "region") %>% 
  dplyr::select(dataset_name = country_region,
                dataset_origin,
                year_range,
                owner_name,
                contact_email,
                date_added)


### MRDB ----

# full data
mrdb_data <- read_mrdb(datasets = c("DisequAlp", "SoilVegVaud")
                       , path = mrdb_data_dir) %>% 
  # handle split historical/recent dataset
  dplyr::mutate(
    Dataset_name = dplyr::replace_when(
      Dataset_name
      , Dataset_name %>% stringr::str_detect("^DisequAlp_") ~ Dataset_name %>% stringr::str_remove("\\_.+")
    )
  )

# # save database extract
# mrdb_out_dir <- file.path("P:", "transfer", "forMarco")
# 
# readr::write_csv(
#   mrdb_data
#   , file = file.path(mrdb_out_dir, paste0("ResurveyDatabase_GloNoMo_extract_"
#                                           , format(Sys.Date(), "%y%m%d")
#                                           , ".csv"))
# )

# summarise year ranges
mrdb_dataset_year_ranges <- mrdb_data %>% 
  dplyr::mutate(Record_year = as.numeric(Record_year)) %>% 
  dplyr::summarise(
    year_range = ifelse(length(unique(Record_year)) == 1
                        , as.character(Record_year)
                        , paste0(min(Record_year, na.rm = TRUE)
                                 , " - "
                                 , max(Record_year, na.rm = TRUE)))
    , .by = Dataset_name
  )

mrdb_metadata <- tibble::tibble(
  dataset_name = unique(mrdb_data$Dataset_name),
  dataset_origin = "ResurveyDatabase",
  owner_name = dplyr::case_when(
    dataset_name %>% stringr::str_detect("DisequAlp") ~ "Sabine Rumpf, Stefan Dullinger",
    dataset_name %>% stringr::str_detect("SoilVegVaud") ~ "Antoine Guisan, Aline Buri, Sabine Rumpf"
  ),
  contact_email = dplyr::case_when(
    dataset_name %>% stringr::str_detect("DisequAlp") ~ "sabine.rumpf@unibas.ch",
    dataset_name %>% stringr::str_detect("SoilVegVaud") ~ "antoine.guisan@unil.ch"
  ),
  date_added = "2026-12-16"
) %>% 
  # add year ranges
  dplyr::left_join(mrdb_dataset_year_ranges
                   , by = c("dataset_name" = "Dataset_name")) %>% 
  dplyr::relocate(year_range
                  , .after = "dataset_origin")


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


# [2] Compile dataset overview table ----

dataset_overview <- dplyr::bind_rows(
  mrdb_metadata,
  gloria_metadata,
  miren_road_metadata,
  miren_trail_metadata_regions
)

# upload to Google Sheet
dataset_overview_gsheet_url <- "https://docs.google.com/spreadsheets/d/1Sa1FsLgyvQzLDtta1bLR3lIvRGd-jfV0HUuuojRpVw4/edit?gid=0#gid=0"

googlesheets4::sheet_write(
  dataset_overview,
  ss = dataset_overview_gsheet_url,
  sheet = "dataset_overview"
)

# [3] Prepare data ----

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
