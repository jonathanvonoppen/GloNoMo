# GloNoMo - Global status, trends, drivers and impacts of non-native plant species in mountain ecosystems

# MIREN survey data cleaning 

# script by Jonathan von Oppen  //  jonathan.vonoppen@unibas.ch
# last updated 27 Nov 2026

pacman::p_load(tidyverse)
source("P:/common/scripts/EcologyGroup_functions_library.R")

field_data_raw_dir <- file.path("MIRENroads_surveys", "data", "2026", "field_data_raw")
field_data_cleaned_dir <- file.path("MIRENroads_surveys", "data", "2026", "field_data_cleaned")

# [A] Supplementary data ----

## ~ observer metadata ----

glonomo_miren_observers <- googlesheets4::read_sheet("https://docs.google.com/spreadsheets/d/1BJfUAgK1MqXfaK_bjw93w1Zc7egn13Wz7bZrwMz__lE/edit?gid=690348309#gid=690348309"
                                                     , sheet = "plot_dates_observers"
                                                     , na = c("", "na")) %>% 
  dplyr::mutate(plot_id = paste0("CHG.", road, ".", site, ".", plot)) %>% 
  dplyr::select(plot_id, observer) %>% 
  dplyr::filter(!is.na(observer))


## ~ Neophyte lookup list ----
  # from InfoSpecies: https://www.infoflora.ch/en/assets/content/documents/neophyten/neophyten_diverses/liste-der-gebietsfremden-arten-der-ch.xlsx

neophyte_lookup_list <- readxl::read_excel("P:/common/data/Databases/InfoSpecies/nonnative_species_CH_InfoSpecies.xlsx"
                   , skip = 7
                   , trim_ws = TRUE
                   , sheet = "Liste_gebietsfremder_Arten") %>% 
  dplyr::filter(Organismengruppe == "Gefaesspflanzen") %>% 
  dplyr::mutate(
    invasive = `Art der Liste der invasiven gebietsfremden Arten der CH?`,
    invasive = dplyr::case_when(
      `Art der Liste der invasiven gebietsfremden Arten der CH?` == "ja" ~ TRUE
      , is.na(`Art der Liste der invasiven gebietsfremden Arten der CH?`) ~ FALSE
    )
  ) %>% 
  dplyr::select(TaxonID, invasive) %>% 
  dplyr::mutate(
    TaxonID = stringr::str_extract(TaxonID, "\\d+$"),
    TaxonID = as.numeric(TaxonID),
    status = "neophyte") %>% 
  dplyr::relocate(invasive
                  , .after = dplyr::everything())


# [B] Plot metadata ----

## ~ load raw data ----
roads_releve_data_raw <- readr::read_tsv(
  file.path(field_data_raw_dir, "metadata", "GloNoMo_MIRENroads_2026_releve_data_260924.csv")
  , locale = readr::locale(encoding = "UTF-16LE")
)

# extract InfoFlora taxon IDs to fill gaps for missing observations
project_ids_InfoFlora <- roads_releve_data_raw %>% 
  dplyr::select(project.id:project.project_name) %>% 
  dplyr::distinct(project.project_name
                  , .keep_all = TRUE)

## ~ quick checks ----

# missing surface cover values
roads_releve_data_raw %>% 
  dplyr::select(name, any_of(paste0(c("total", "trees", "litter", "soil", "rocks", "water"), "_cover"))) %>% 
  dplyr::filter(if_any(contains("cover"), ~ is.na(.x)))
#' total veg cover missing in FP.12.1 (guesstimate from cumulative cover?)
#' tree cover missing in FP.06.2 (should both be 0)
#' water cover missing in FP.13.2, FP.20.1, SP.11.3 (should all be 0)

# cover sum mismatches
roads_releve_data_raw %>% 
  dplyr::select(name, any_of(paste0(c("total", "litter", "soil", "rocks", "water"), "_cover"))) %>% 
  dplyr::mutate(cover_sum = rowSums(across(contains("cover")), na.rm = T)) %>% 
  dplyr::filter(cover_sum != 100)
#' adjust total_cover such that sums match


## ~ cleaning ----
roads_releve_data_cleaned <- roads_releve_data_raw %>% 
  
  # select relevant columns
  tidylog::select(
    InfoFlora_releve_id = id,
    road = project.project_name,
    plot_id = name,
    cover_vascular = total_cover,
    cover_trees = trees_cover,
    cover_litter = litter_cover,
    cover_soil = soil_cover,
    cover_rocks = rocks_cover,
    cover_water = water_cover,
    remark,
    date_time_last_modified = last_modified_when
  ) %>% 
  
  # add date_time_start and location columns from raw species data
  dplyr::left_join(roads_species_data_raw %>% 
                     dplyr::select(InfoFlora_releve_id = releve_id, 
                                   date_time_start = date_start,
                                   x, y,
                                   crs_epsg = srid,
                                   hor_accuracy = xy_precision,
                                   altitude = altitude_min) %>% 
                     dplyr::group_by(InfoFlora_releve_id) %>% 
                     dplyr::arrange(date_time_start) %>% 
                     dplyr::slice_head(n = 1)
                   , by = "InfoFlora_releve_id") %>% 
  tidylog::relocate(date_time_start
                    , .before = date_time_last_modified) %>% 
  
  # transform date_time_last_modified to date_time & correct timezone
  pipeMessage("Correct date_time format and time zone...") %>% 
  tidylog::mutate(date_time_last_modified = lubridate::dmy_hm(date_time_last_modified
                                                              , tz = "CET"),
                  date_time_start = date_time_start %>% lubridate::force_tz("CET")) %>% 
  
  # add missing plots
  dplyr::bind_rows(
    tibble::tribble(
      ~ road,         ~ plot_id, ~ cover_vascular, ~ cover_trees, ~ cover_litter, ~ cover_soil, ~ cover_rocks, ~ cover_water,      ~ remark,  ~ date_time_start, ~ date_time_last_modified,     ~ x,     ~ y, ~ crs_epsg, ~ hor_accuracy, ~ altitude,
      "Ofenpass", "CHG.OP.04.2",               89,            10,              1,            9,             1,             0, NA_character_, "16/07/2026 09:40",        "16/07/2026 21:16", 2804865, 1175117,       2056,              5,   NA_real_,
      "Ofenpass", "CHG.OP.16.1",               90,             0,              2,            0,             8,             0, NA_character_, "14/07/2026 08:56",        "14/07/2026 19:00", 2816906, 1169992,       2056,              4,   NA_real_,
    ) %>% 
      dplyr::mutate(dplyr::across(dplyr::starts_with("date_time_")
                                  , ~ lubridate::dmy_hm(.x, tz = "CET")))
  ) %>% 
  dplyr::arrange(road, plot_id) %>% 
  
  # adjust cover sum mismatches
  pipeMessage("Adjust cover sum mismatches...") %>% 
  tidylog::mutate(
    cover_sum = rowSums(across(all_of(paste0("cover_", c("vascular", "litter", "soil", "rocks", "water")))), na.rm = T),
    cover_vascular = dplyr::case_when(cover_sum != 100 ~ cover_vascular - (cover_sum - 100)
                                      , TRUE ~ cover_vascular),
    cover_sum = NULL
  ) %>% 

  # add observer names
  pipeMessage("Adding observer labels ...") %>% 
  tidylog::left_join(glonomo_miren_observers
                     , by = "plot_id") %>% 
  dplyr::relocate(observer
                  , .after = dplyr::everything())

# save
readr::write_csv(roads_releve_data_cleaned
                 , file.path(field_data_cleaned_dir, "GloNoMo_MIRENroads_2026_releve_metadata_cleaned.csv"))


## ~ > InfoFlora export ----
roads_releve_data_for_IF <- roads_releve_data_raw %>% 
  
  # transform date_time_last_modified to date_time & correct timezone
  pipeMessage("Correct date_time format and time zone...") %>% 
  tidylog::mutate(last_modified_when = lubridate::dmy_hm(last_modified_when
                                                         , tz = "CET")
  ) %>% 
  
  # add missing plots
  dplyr::bind_rows(
    tibble::tribble(
      ~ project.project_name, ~ name, ~ total_cover, ~ trees_cover, ~ litter_cover, ~ soil_cover, ~ rocks_cover, ~ water_cover,    ~ remark, ~ last_modified_when,
      "Ofenpass", "CHG.OP.04.2",               89,            10,              1,            9,             1,             0, NA_character_,   "16/07/2026 21:16", 
      "Ofenpass", "CHG.OP.16.1",               90,             0,              2,            0,             8,             0, NA_character_,   "14/07/2026 19:00", 
    ) %>% 
      dplyr::mutate(dplyr::across(dplyr::starts_with("last_modified")
                                  , ~ lubridate::dmy_hm(.x, tz = "CET")))
  ) %>% 
  dplyr::arrange(project.project_name, name) %>% 
  
  # adjust cover sum mismatches
  pipeMessage("Adjust cover sum mismatches...") %>% 
  tidylog::mutate(
    cover_sum = rowSums(across(all_of(paste0(c("total", "litter", "soil", "rocks", "water"), "_cover"))), na.rm = T),
    total_cover = dplyr::case_when(cover_sum != 100 ~ total_cover - (cover_sum - 100)
                                      , TRUE ~ total_cover),
    cover_sum = NULL
  ) %>% 
  
  # fill in missing values for project metadata
  dplyr::rows_patch(project_ids_InfoFlora
                    , by = "project.project_name"
                    , unmatched = "ignore")

# export
releve_file_for_IF <- file.path("MIRENroads_surveys", "data", "2026", "collaborations", "InfoFlora", "releves_MIRENroads_2026_Ecology_UniBasel.csv")
if(!file.exists(releve_file_for_IF))
  readr::write_csv(roads_releve_data_for_IF
                   , releve_file_for_IF)


# [C] Species data ----

## ~ load raw data ----
# road survey species data
roads_species_data_raw <- readr::read_tsv(
  file.path(field_data_raw_dir, "species_data", "GloNoMo_MIRENroads_2026_species_data_260912a.csv")
  , locale = readr::locale(encoding = "UTF-16LE")
)

# extract InfoFlora taxon IDs to fill gaps for missing observations
species_ids_InfoFlora <- roads_species_data_raw %>% 
  dplyr::select(v_accepted_taxon_id:taxon_orig) %>% 
  dplyr::distinct(taxon_orig
                  , .keep_all = TRUE)


## ~ cleaning ----
roads_species_data_cleaned <- roads_species_data_raw %>% 
  
  # add missing entries
  pipeMessage("Add missing species records ...") %>% 
  dplyr::bind_rows(
    # CHG.OP.10.1:  1 species missing
    # CHG.FP.19.3:  1 species missing
    # CHG.SP.09.1: 83 species missing
    # CHG.SP.10.3: 70 species missing
    # CHG.SP.12.1: 51 species missing
    readr::read_csv(file.path(field_data_raw_dir, "species_data", "GloNoMo_MIRENroads_2026_species_data_missingRecords_261019.csv")
                    , show_col_types = FALSE) %>% 
      # drop plot_id column (will be added for all later on)
      dplyr::select(-plot_id) %>% 
      # fix date/time column format
      dplyr::mutate(
        dplyr::across(c(date_start, date_end, last_modified_when)
                      , ~ lubridate::dmy_hm(.x, tz = "Europe/Zurich"))
      ) %>% 
      dplyr::rows_patch(species_ids_InfoFlora
                        , by = "taxon_orig"
                        , unmatched = "ignore") %>% 
      # add missing accepted names and IDs for taxa occurring only once (from https://infoflora.ch)
      tidylog::mutate(
        taxon.taxon_name = dplyr::replace_when(
          taxon.taxon_name
          , is.na(taxon.taxon_name) & taxon_orig == "Saxifraga exarata subsp. exarata" ~ "Saxifraga exarata Vill. subsp. exarata"
          , is.na(taxon.taxon_name) & taxon_orig == "Senecio inaequidens" ~ "Senecio inaequidens DC."
          , is.na(taxon.taxon_name) & taxon_orig == "Astragalus cf. alpinus" ~ "Astragalus alpinus L."
          , is.na(taxon.taxon_name) & taxon_orig == "Androsace obtusifolia" ~ "Androsace obtusifolia All."
        ),
        v_accepted_taxon_id = dplyr::replace_when(
          v_accepted_taxon_id
          , is.na(v_accepted_taxon_id) & taxon_orig == "Saxifraga exarata subsp. exarata" ~ 1041740
          , is.na(v_accepted_taxon_id) & taxon_orig == "Senecio inaequidens" ~ 1043360
          , is.na(v_accepted_taxon_id) & taxon_orig == "Astragalus cf. alpinus" ~ 1005790
          , is.na(v_accepted_taxon_id) & taxon_orig == "Androsace obtusifolia" ~ 1003600
        )
      )
  ) %>% 
  # select relevant columns
  tidylog::select(road = project.project_name,
                  InfoFlora_releve_id = releve_id,
                  InfoFlora_obs_id = obs_id,
                  taxon_name = taxon.taxon_name,
                  taxon_accepted_id = v_accepted_taxon_id,
                  taxon_orig,
                  cf = determinavit_cf,
                  cover_perc = supplements.cover_abs,
                  remark = rem
                  ) %>% 
  
  # filter for MIREN roads data
  pipeMessage("Filter for MIRENroads records...") %>% 
  tidylog::filter(
    road %in% c("Ofenpass", "Flüelapass", "Umbrail/Stelvio")
  ) %>% 
  
  # add plot IDs
  tidylog::left_join(roads_releve_data_cleaned %>% dplyr::select(InfoFlora_releve_id, plot_id)
                     , by = "InfoFlora_releve_id") %>% 
  tidylog::relocate(plot_id
                    , .after = InfoFlora_releve_id) %>% 

  # transfer misassigned species to different releve
  pipeMessage("Transfer misassigned species to correct releve...") %>% 
  tidylog::mutate(
    plot_id = dplyr::replace_when(
      plot_id,
      # CHG.OP.16.3 -> CHG.OP.16.1
      plot_id == "CHG.OP.16.3" & InfoFlora_obs_id >= 20050922 ~ "CHG.OP.16.1",
      # CHG.OP.15.1 -> CHG.OP.04.2
      plot_id == "CHG.OP.15.1" & InfoFlora_obs_id >= 20062235 ~ "CHG.OP.04.2")
  ) %>% 
  # remove extra entries
  pipeMessage("Remove one duplicated entry ...") %>% 
  tidylog::filter(
    # CHG.OP.13.1:  1 extra species
    !(InfoFlora_obs_id == 20007056 & taxon_orig == "Gentiana ciliata" & is.na(cover_perc))  # duplicated Gentiana ciliata without cover value
  ) %>% 
  
  # extract binomial species names
  pipeMessage("Extract binomial species names and author codes ...") %>% 
  dplyr::mutate(
    species_name_temp = stringr::str_squish(taxon_name)
  ) %>% 
    # special case: move a mid-string author code (e.g. "L.") that appears
      # *before* an infraspecific rank marker to the end of the string
  tidylog::mutate(
    species_name_temp = stringr::str_replace(
      species_name_temp,
      "^([A-Z][a-z]+\\s[a-z-]+)\\s+([A-Z][A-Za-z]*\\.)\\s+(subsp|var|f)\\.?\\s+([a-z-]+)\\.?$",
      "\\1 \\3. \\4 \\2"
    )
  ) %>% 
  tidylog::separate_wider_regex(
    species_name_temp,
    patterns = c(
      species_name = paste0(
        "^[A-Z][a-z]+",                                 # genus
        "\\s[×x]?[a-z-]+",                              # species epithet (exactly one word)
        "(?:\\s(?:subsp|var|f)\\.?\\s[×x]?[a-z-]+)?",   # optional infraspecific rank + epithet
        "(?:\\saggr?\\.?)?"                             # optional aggregate marker, incl. period
      ),
      "\\s*",
      author = ".*$"
    )
    , too_few = "align_start"
    , cols_remove = TRUE
  ) %>% 
  dplyr::relocate(species_name, author
                  , .after = cf) %>% 
  
  # extract abundance codes from remarks column
  pipeMessage("Extract abundance codes ...") %>% 
  tidylog::mutate(
    abundance_MIREN = stringr::str_extract(stringr::str_to_title(remark)
                                           , "^Ab\\d|^A \\d"),
    abundance_MIREN = stringr::str_replace(abundance_MIREN, "A\\s(?=\\d)|A(?=\\d)", "Ab"),
    abundance_MIREN = dplyr::replace_when(
      abundance_MIREN,
      is.na(abundance_MIREN) & stringr::str_detect(taxon_orig, "Ab\\d") ~ taxon_orig
    ),
    # remove extra leading " ;"
    remark = stringr::str_remove(stringr::str_to_title(remark), "^(Ab\\d|A \\d)[\\s,;]*"),
    remark = dplyr::replace_when(
      remark,
      remark == "" ~ NA_character_
    )
  ) %>% 
  dplyr::relocate(abundance_MIREN
                  , .after = cover_perc) %>% 
  
  # add missing abundances
  pipeMessage("Set missing abundances for > 10% cover to Ab3 ...") %>% 
  tidylog::mutate(
    abundance_MIREN = dplyr::replace_when(
      abundance_MIREN,
      is.na(abundance_MIREN) & cover_perc > 10 ~ "Ab3")
  ) %>% 
  
  # correct erroneous cover values
  pipeMessage("Set erroneous zero cover value to NA ...") %>% 
  tidylog::mutate(
    remark = dplyr::replace_when(
      remark,
      cover_perc == 0 ~ "Erroneous cover value 0 was set to NA"),
    cover_perc = dplyr::replace_when(
      cover_perc,
      cover_perc == 0 ~ NA_real_)
  ) %>% 
  
  # add supplementary data: 
    # Neophyte status
  pipeMessage("Adding neophyte/native labels ...") %>% 
  tidylog::left_join(neophyte_lookup_list
                     , by = c(taxon_accepted_id = "TaxonID")
  ) %>% 
  dplyr::relocate(c(status, invasive)
                  , .after = taxon_accepted_id) %>% 
  tidylog::mutate(
    status = dplyr::replace_when(
      status
      , is.na(status) ~ "native")
  ) %>% 
  
  # sort
  dplyr::arrange(road, plot_id)

# save
readr::write_csv(roads_species_data_cleaned
                 , file.path(field_data_cleaned_dir, "GloNoMo_MIRENroads_2026_species_data_cleaned.csv"))

  
## ~ > InfoFlora export ----
roads_species_data_for_IF <- roads_species_data_raw %>% 
  
  # add missing entries
  pipeMessage("Add missing species records ...") %>% 
  dplyr::bind_rows(
    # CHG.OP.10.1:  1 species missing
    # CHG.FP.19.3:  1 species missing
    # CHG.SP.09.1: 83 species missing
    # CHG.SP.10.3: 70 species missing
    # CHG.SP.12.1: 51 species missing
    readr::read_csv(file.path(field_data_raw_dir, "species_data", "GloNoMo_MIRENroads_2026_species_data_missingRecords_261019.csv")
                    , show_col_types = FALSE) %>% 
      # drop plot_id column (will be added for all later on)
      dplyr::select(-plot_id) %>% 
      # fix date/time column format
      dplyr::mutate(
        dplyr::across(c(date_start, date_end, last_modified_when)
                      , ~ lubridate::dmy_hm(.x, tz = "Europe/Zurich"))
      ) %>% 
      dplyr::rows_patch(species_ids_InfoFlora
                        , by = "taxon_orig"
                        , unmatched = "ignore") %>% 
      # add missing accepted names and IDs for taxa occurring only once (from https://infoflora.ch)
      tidylog::mutate(
        taxon.taxon_name = dplyr::replace_when(
          taxon.taxon_name
          , is.na(taxon.taxon_name) & taxon_orig == "Saxifraga exarata subsp. exarata" ~ "Saxifraga exarata Vill. subsp. exarata"
          , is.na(taxon.taxon_name) & taxon_orig == "Senecio inaequidens" ~ "Senecio inaequidens DC."
          , is.na(taxon.taxon_name) & taxon_orig == "Astragalus cf. alpinus" ~ "Astragalus alpinus L."
          , is.na(taxon.taxon_name) & taxon_orig == "Androsace obtusifolia" ~ "Androsace obtusifolia All."
        ),
        v_accepted_taxon_id = dplyr::replace_when(
          v_accepted_taxon_id
          , is.na(v_accepted_taxon_id) & taxon_orig == "Saxifraga exarata subsp. exarata" ~ 1041740
          , is.na(v_accepted_taxon_id) & taxon_orig == "Senecio inaequidens" ~ 1043360
          , is.na(v_accepted_taxon_id) & taxon_orig == "Astragalus cf. alpinus" ~ 1005790
          , is.na(v_accepted_taxon_id) & taxon_orig == "Androsace obtusifolia" ~ 1003600
        )
      )
  ) %>% 
  # # select relevant columns
  # tidylog::select(road = project.project_name,
  #                 InfoFlora_releve_id = releve_id,
  #                 InfoFlora_obs_id = obs_id,
  #                 taxon_name = taxon.taxon_name,
  #                 taxon_accepted_id = v_accepted_taxon_id,
  #                 taxon_orig,
  #                 cf = determinavit_cf,
  #                 cover_perc = supplements.cover_abs,
  #                 remark = rem
  # ) %>% 
  
  # filter for MIREN roads data
  pipeMessage("Filter for MIRENroads records...") %>% 
  tidylog::filter(
    project.project_name %in% c("Ofenpass", "Flüelapass", "Umbrail/Stelvio")
  ) %>% 
  
  # add plot IDs
  tidylog::left_join(roads_releve_data_cleaned %>% dplyr::select(releve_id = InfoFlora_releve_id, name = plot_id)
                     , by = "releve_id") %>% 
  tidylog::relocate(name
                    , .after = releve_id) %>% 
  
  # transfer misassigned species to different releve
  pipeMessage("Transfer misassigned species to correct releve...") %>% 
  tidylog::mutate(
    name = dplyr::replace_when(
      name,
      # CHG.OP.16.3 -> CHG.OP.16.1
      name == "CHG.OP.16.3" & obs_id >= 20050922 ~ "CHG.OP.16.1",
      # CHG.OP.15.1 -> CHG.OP.04.2
      name == "CHG.OP.15.1" & obs_id >= 20062235 ~ "CHG.OP.04.2")
  ) %>% 
  # remove extra entries
  pipeMessage("Remove one duplicated entry ...") %>% 
  tidylog::filter(
    # CHG.OP.13.1:  1 extra species
    !(obs_id == 20007056 & taxon_orig == "Gentiana ciliata" & is.na(supplements.cover_abs))  # duplicated Gentiana ciliata without cover value
  ) %>% 
  
  # # extract binomial species names
  # pipeMessage("Extract binomial species names and author codes ...") %>% 
  # dplyr::mutate(
  #   species_name_temp = stringr::str_squish(taxon_name)
  # ) %>% 
  # # special case: move a mid-string author code (e.g. "L.") that appears
  # # *before* an infraspecific rank marker to the end of the string
  # tidylog::mutate(
  #   species_name_temp = stringr::str_replace(
  #     species_name_temp,
  #     "^([A-Z][a-z]+\\s[a-z-]+)\\s+([A-Z][A-Za-z]*\\.)\\s+(subsp|var|f)\\.?\\s+([a-z-]+)\\.?$",
  #     "\\1 \\3. \\4 \\2"
  #   )
  # ) %>% 
  # tidylog::separate_wider_regex(
  #   species_name_temp,
  #   patterns = c(
  #     species_name = paste0(
  #       "^[A-Z][a-z]+",                                 # genus
  #       "\\s[×x]?[a-z-]+",                              # species epithet (exactly one word)
  #       "(?:\\s(?:subsp|var|f)\\.?\\s[×x]?[a-z-]+)?",   # optional infraspecific rank + epithet
  #       "(?:\\saggr?\\.?)?"                             # optional aggregate marker, incl. period
  #     ),
  #     "\\s*",
  #     author = ".*$"
  #   )
  #   , too_few = "align_start"
  #   , cols_remove = TRUE
  # ) %>% 
  # dplyr::relocate(species_name, author
  #                 , .after = cf) %>% 
  # 
  # # extract abundance codes from remarks column
  # pipeMessage("Extract abundance codes ...") %>% 
  # tidylog::mutate(
  #   abundance_MIREN = stringr::str_extract(stringr::str_to_title(remark)
  #                                          , "^Ab\\d|^A \\d"),
  #   abundance_MIREN = stringr::str_replace(abundance_MIREN, "A\\s(?=\\d)|A(?=\\d)", "Ab"),
  #   abundance_MIREN = dplyr::replace_when(
  #     abundance_MIREN,
  #     is.na(abundance_MIREN) & stringr::str_detect(taxon_orig, "Ab\\d") ~ taxon_orig
  #   ),
  #   # remove extra leading " ;"
  #   remark = stringr::str_remove(stringr::str_to_title(remark), "^(Ab\\d|A \\d)[\\s,;]*"),
  #   remark = dplyr::replace_when(
  #     remark,
  #     remark == "" ~ NA_character_
  #   )
  # ) %>% 
  # dplyr::relocate(abundance_MIREN
  #                 , .after = cover_perc) %>% 
  # 
  # # add missing abundances
  # pipeMessage("Set missing abundances for > 10% cover to Ab3 ...") %>% 
  # tidylog::mutate(
  #   abundance_MIREN = dplyr::replace_when(
  #     abundance_MIREN,
  #     is.na(abundance_MIREN) & cover_perc > 10 ~ "Ab3")
  # ) %>% 
  
  # correct erroneous cover values
  pipeMessage("Set erroneous zero cover value to NA ...") %>% 
  tidylog::mutate(
    rem = dplyr::replace_when(
      rem,
      supplements.cover_abs == 0 ~ "Erroneous cover value 0 was set to NA"),
    supplements.cover_abs = dplyr::replace_when(
      supplements.cover_abs,
      supplements.cover_abs == 0 ~ NA_real_)
  ) %>% 
  
  # # add supplementary data: 
  # # Neophyte status
  # pipeMessage("Adding neophyte/native labels ...") %>% 
  # tidylog::left_join(neophyte_lookup_list
  #                    , by = c(taxon_accepted_id = "TaxonID")
  # ) %>% 
  # dplyr::relocate(status
  #                 , .after = taxon_accepted_id) %>% 
  # tidylog::mutate(
  #   status = dplyr::replace_when(
  #     status,
  #     is.na(status) ~ "native")
  # ) %>% 
  
  # sort
  dplyr::arrange(project.project_name, name)

# export
species_file_for_IF <- file.path("MIRENroads_surveys", "data", "2026", "collaborations", "InfoFlora", "observations_MIRENroads_2026_Ecology_UniBasel.csv")
if(!file.exists(species_file_for_IF))
  readr::write_csv(roads_species_data_for_IF
                   , species_file_for_IF)


# [D] Site metadata ----

## ~ load raw data ----
roads_site_data_raw <- readxl::read_excel(
  file.path(field_data_raw_dir, "metadata", "GloNoMo_MIRENroads_2026_site_comments.xlsx")
)

## ~ cleaning ----
roads_site_data_cleaned <- roads_site_data_raw %>% 
  
  # adjust Stelvio road label
  tidylog::mutate(
    road = dplyr::replace_when(
      road,
      road == "Stelvio" ~ "Umbrail/Stelvio"
    )
  )

# save
readr::write_csv(roads_site_data_cleaned
                 , file.path(field_data_cleaned_dir, "GloNoMo_MIRENroads_2026_site_metadata_cleaned.csv"))


# [E] Plot boundary points layers ----

## ~ Ofenpass ----
roads_plot_points_op_raw_1 <- sf::read_sf(
  file.path(field_data_raw_dir, "location_data", "ofenpass", "measured_points_ofenpass_260810.gpkg")
)
roads_plot_points_op_raw_2 <- sf::read_sf(
  file.path(field_data_raw_dir, "location_data", "ofenpass", "measured_points_ofenpass_wo_latlon_260810.gpkg")
)

roads_plot_points_op_cleaned <- roads_plot_points_op_raw_1 %>% 
  
  dplyr::bind_rows(roads_plot_points_op_raw_2 %>% 
                     dplyr::select(-position) %>% 
                     # dplyr::rowwise() %>% 
                     tidylog::mutate(
                       lon = sf::st_coordinates(.)[,1],
                       lat = sf::st_coordinates(.)[,2]
                     )) %>% 
  
  # fix times for logger burial from picture timestamps
  tidylog::mutate(
    date_time = lubridate::as_datetime(date_time),
    date_time = dplyr::replace_when(
      date_time,
      site_id ==  1                    ~ lubridate::ymd_hm("2026-07-07 08:57"),
      site_id ==  3                    ~ lubridate::ymd_hm("2026-07-07 08:16"),
      site_id ==  4 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-05 15:01"),
      site_id ==  4 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-05 16:18"),
      site_id ==  5 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-05 11:38"),
      site_id ==  5 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-05 12:19"),
      site_id ==  6 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-05 09:08"),
      site_id ==  6 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-05 10:09"),
      site_id ==  7 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-03 09:26"),
      site_id ==  7 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-03 10:30"),
      site_id ==  8 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-04 09:12"),
      site_id ==  8 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-04 10:01"),
      site_id ==  9 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-02 15:23"),
      site_id ==  9 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-03 14:22"),
      site_id == 10 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-02 09:23"),
      site_id == 10 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-02 19:25"),
      site_id == 11 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-07 13:08"),
      site_id == 11 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-07 13:43"),
      site_id == 12 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-07 14:27"),
      site_id == 12 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-07 14:58"),
      site_id == 13 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-07 16:27"),
      site_id == 13 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-08 08:59"),
      site_id == 14 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-08 09:54"),
      site_id == 14 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-08 10:20"),
      site_id == 15 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-08 11:33"),
      site_id == 15 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-08 11:55"),
      site_id == 16 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-09 11:15"),
      site_id == 16 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-09 11:45"),
      site_id == 17 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-09 09:43"),
      site_id == 17 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-09 10:22"),
      site_id == 18 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-09 08:22"),
      site_id == 18 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-09 08:58"),
      site_id == 19 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-08 15:18"),
      site_id == 19 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-08 15:42"),
      site_id == 20 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-08 14:13"),
      site_id == 20 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-08 14:38")
    ),
    date_time = lubridate::force_tz(date_time, "Europe/Zurich"),
    
    # complete site_id string to match other tables
    site_id = stringr::str_pad(string = site_id
                               , width = 2
                               , side = "left"
                               , pad = "0"),
    site_id = paste0("OP.", site_id)
  ) %>% 
  
  # fix mistakes
  tidylog::mutate(
    # ~ mislabelled point_ids
    point_id = dplyr::replace_when(
      point_id
      , site_id == "OP.01" & point_id == "I" & material == "metal" ~ "J"
      , site_id == "OP.15" & point_id == "A" & stringr::str_detect(comment, "40cm right") ~ "J"
    ),
    # ~ missing material values
    material = dplyr::replace_when(
      material
      , site_id == "OP.09" & point_id == "I" ~ "wood"
      , stringr::str_detect(comment, "[Nn]ot marked|[Nn]o permanent marker") ~ "not_marked"
      # ~ replace "NA" with "temp_logger" label in material column
      , !is.na(logger_id) ~ "temp_logger"
    )
  ) %>% 
  
  # sort by site and point
  dplyr::arrange(site_id, point_id)

### > compare to SNP points ----
snp_points <- sf::st_read(file.path("MIRENroads_surveys", "data", "2026", "collaborations", "SNP", "260810_miren_road_points_snp_remeasured", "miren_site.gdb"))


## ~ Flüela ----
roads_plot_points_fp_raw <- sf::read_sf(
  file.path(field_data_raw_dir, "location_data", "fluelapass", "measured_points_fluela_260807.gpkg")
)

roads_plot_points_fp_cleaned <- roads_plot_points_fp_raw %>% 
  
  # fix times for logger burial from picture timestamps
  tidylog::mutate(
    date_time = lubridate::as_datetime(date_time),
    date_time = dplyr::replace_when(
      date_time,
      site_id ==  1                    ~ lubridate::ymd_hm("2026-07-18 16:07"),
      site_id ==  2 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-18 10:32"),
      site_id ==  2 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-18 11:57"),
      site_id ==  3 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-01 09:41"),
      site_id ==  3 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-01 10:19"),
      site_id ==  4 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-30 15:40"),
      site_id ==  4 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-02 08:36"),
      site_id ==  5 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-18 14:19"),
      site_id ==  6 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-30 10:05"),
      site_id ==  6 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-30 11:04"),
      site_id ==  7 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-07 11:06"),
      site_id ==  8 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-07 14:32"),
      site_id ==  9 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-01 11:24"),
      site_id ==  9 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-01 11:55"),
      site_id == 10 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-28 12:33"),
      site_id == 10 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-28 13:12"),
      site_id == 11 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-28 09:54"),
      site_id == 11 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-28 10:33"),
      site_id == 12 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-24 13:59"),
      site_id == 12 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-24 17:06"),
      site_id == 13 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-23 17:24"),
      site_id == 13 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-23 18:40"),
      site_id == 14 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-23 14:24"),
      site_id == 14 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-23 15:49"),
      site_id == 15 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-23 12:08"),
      site_id == 15 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-23 11:51"),
      site_id == 16 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-19 15:21"),
      site_id == 16 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-19 16:17"),
      site_id == 17 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-19 13:17"),
      site_id == 17 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-19 14:17"),
      site_id == 18 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-19 11:07"),
      site_id == 18 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-19 12:03"),
      site_id == 19 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-19 09:04"),
      site_id == 19 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-19 09:55"),
      site_id == 20 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-15 08:21"),
      site_id == 20 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-15 08:50")
    ),
    date_time = lubridate::force_tz(date_time, "Europe/Zurich"),
    
    # complete site_id string to match other tables
    site_id = stringr::str_pad(string = site_id
                               , width = 2
                               , side = "left"
                               , pad = "0"),
    site_id = paste0("FP.", site_id)
  ) %>% 
  
  # fix mistakes
  tidylog::mutate(
    # ~ misplaced comment in logger_id column
    comment = dplyr::replace_when(
      comment
      , site_id == "FP.01" & point_id == "I" ~ "See J"
    ),
    logger_id = dplyr::replace_when(
      logger_id
      , site_id == "FP.01" & point_id == "I" ~ NA_character_
    ),
    # ~ mislabelled point_ids
    point_id = dplyr::replace_when(
      point_id
      , site_id == "FP.05" & point_id == "G" ~ "H"
      , site_id == "FP.19" & point_id == "H" & stringr::str_detect(comment, "In boulder field") ~ "D"
    ),
    # ~ mislabelled site_id 
    site_id = dplyr::replace_when(
      site_id
      , site_id == "FP.11" & point_id == "G" & stringr::str_detect(comment, "Ca 1m NE") ~ "FP.10"
    ),
    # ~ non-NAs in logger_id for non-logger points
    logger_id = dplyr::replace_when(
      logger_id
      , point_id == "[A-J]" | logger_id == "" ~ NA_character_
    ),
    # ~ missing material values
    material = dplyr::replace_when(
      material
      , site_id == "FP.02" & point_id == "D" ~ "wood"
      , stringr::str_detect(comment, "[Nn]ot marked") ~ "not_marked"
    # ~ replace "NA" with "temp_logger" label in material column
      , !is.na(logger_id) ~ "temp_logger"
    )
  ) %>% 
  
  # sort by site and point
  dplyr::arrange(site_id, point_id)


## ~ Umbrail/Stelvio ----
roads_plot_points_sp_raw <- sf::read_sf(
  file.path(field_data_raw_dir, "location_data", "umbrail_stelvio", "measured_points_umbrail_stelvio_260827.gpkg")
)

roads_plot_points_sp_cleaned <- roads_plot_points_sp_raw %>% 
  # correct points that were remeasured during survey
  tidylog::filter(
    # SP.07 I,J
    !(site_id == 5 & point_id %in% c("A", "B", "C", "H", "T1")),
    !(site_id == 7 & point_id %in% c("I", "J"))
  ) %>% 
  dplyr::bind_rows(
    tibble::tribble(
      ~ site_id, ~ point_id, ~ material,   ~ logger_id,                                                                                         ~ comment,                          ~ date_time,              ~ lat,              ~ lon, ~ accuracy_h, 
              4,       "T1", NA_character_,   "A5534E",                                              "1m W from third guardrail post counting from above", lubridate::as_datetime("2026-08-29"),  46.59383439666667, 10.428883053333333,       0.1096,    
              4,       "T3", NA_character_,   "A55343",                                "1m SW from rock with moss cushions & 25cm NW from big moss patch", lubridate::as_datetime("2026-08-29"),  46.59396198666666, 10.427964048333335,       0.1746, 
              5,        "A",    "metal", NA_character_,                                                "1.5m S of 5th guardrail post counting from above", lubridate::as_datetime("2026-09-01"),        46.59399378,  10.43017756166667,        0.091,
              5,        "B",     "wood", NA_character_, "just NE of large Carlina above cattle trail & 1.5m SW of 5th guardrail post counting from above", lubridate::as_datetime("2026-09-01"),  46.59399995166667, 10.430155463333332,       0.0906,
              5,        "C",     "wood", NA_character_,                              "2.5m NNW of road post & 3m E of Larix tree at edge of open pasture", lubridate::as_datetime("2026-09-01"),  46.59417987166667, 10.430315786666664,         0.11,
              5,        "H",     "wood", NA_character_,                             "3.5m NE of road post & 3m SE of the middle one of three tree stumps", lubridate::as_datetime("2026-09-01"), 46.594192979999995, 10.430336703333333,         0.11,
              5,       "T1", NA_character_,   "A5537E",                              "3m NE of road post & 3m SSE of the middle one of three tree stumps", lubridate::as_datetime("2026-09-01"),  46.59418008833333, 10.430336900000002,       0.1151,
              7,        "I",     "wood", NA_character_,                                         "1m SE from rock at bottom of slope & + extra metal tube", lubridate::as_datetime("2026-09-01"),  46.58402536666667, 10.435975121666669,       0.1551,
              7,        "J",    "metal", NA_character_,                                                                            "ca 3m NNW from gully", lubridate::as_datetime("2026-09-01"),  46.58400910333333, 10.435963398333335,       0.1351
    ) %>% 
    sf::st_as_sf(coords = c("lon", "lat"), crs = "EPSG:4326") %>% 
    dplyr::rename(geom = geometry)
  ) %>% 
  
  # fix times for logger burial from picture timestamps
  tidylog::mutate(
    date_time = lubridate::as_datetime(date_time),
    date_time = dplyr::replace_when(
      date_time,
      site_id ==  1 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-16 11:28"),
      site_id ==  1 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-16 12:07"),
      site_id ==  2 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-14 16:54"),
      site_id ==  2 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-14 17:24"),
      site_id ==  3                    ~ lubridate::ymd_hm("2026-08-03 15:38"),
      site_id ==  4 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-29 15:23"),
      site_id ==  4 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-29 15:31"),
      site_id ==  5                    ~ lubridate::ymd_hm("2026-09-01 18:34"),  # logger SP.05.T1 originally buried on 16/07 but moved when remeasuring before survey
      site_id ==  6 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-14 11:13"),
      site_id ==  6 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-14 12:03"),
      site_id ==  7 & point_id == "T1" ~ lubridate::ymd_hm("2026-07-16 14:03"),
      site_id ==  7 & point_id == "T3" ~ lubridate::ymd_hm("2026-07-16 14:49"),
      site_id ==  8 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-02 11:28"),
      site_id ==  8 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-02 11:59"),
      site_id ==  9 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-02 13:19"),
      site_id ==  9 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-02 13:45"),
      site_id == 10 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-02 14:35"),
      site_id == 10 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-02 15:13"),
      site_id == 11 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-02 17:19"),
      site_id == 11 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-02 17:50"),
      site_id == 12 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-02 15:58"),
      site_id == 12 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-02 16:40"),
      site_id == 13 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-03 08:46"),
      site_id == 13 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-03 09:19"),
      site_id == 14 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-03 09:55"),
      site_id == 14 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-03 10:29"),
      site_id == 15 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-03 11:04"),
      site_id == 15 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-03 11:40"),
      site_id == 16 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-03 12:13"),
      site_id == 16 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-03 12:45"),
      site_id == 17 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-11 08:12"),
      site_id == 17 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-11 08:43"),
      site_id == 18 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-11 09:34"),
      site_id == 18 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-11 10:07"),
      site_id == 19 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-11 11:06"),
      site_id == 19 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-11 11:26"),
      site_id == 20 & point_id == "T1" ~ lubridate::ymd_hm("2026-08-11 12:55"),
      site_id == 20 & point_id == "T3" ~ lubridate::ymd_hm("2026-08-11 13:19")
    ),
    date_time = lubridate::force_tz(date_time, "Europe/Zurich"),
    
    # complete site_id string to match other tables
    site_id = stringr::str_pad(string = site_id
                               , width = 2
                               , side = "left"
                               , pad = "0"),
    site_id = paste0("SP.", site_id)
  ) %>% 
  
  # fix mistakes
  tidylog::mutate(
    # ~ mislabelled point_ids
    point_id = dplyr::replace_when(
      point_id
      , site_id == "SP.11" & point_id == "B" & stringr::str_detect(comment, "30cm N") ~ "I"
    ),
    # ~ non-NAs in logger_id for non-logger points
    logger_id = dplyr::replace_when(
      logger_id
      , point_id == "[A-J]" | logger_id == "" ~ NA_character_
    ),
    # ~ missing material values
    material = dplyr::replace_when(
      material
      , site_id == "SP.17" & point_id == "D" ~ "wood"
      # ~ replace "NA" with "temp_logger" label in material column
      , !is.na(logger_id) ~ "temp_logger"
    )
  ) %>% 
  
  # sort by site and point
  dplyr::arrange(site_id, point_id)

## >> combine tables ----
roads_plot_points_all_cleaned <- dplyr::bind_rows(
  roads_plot_points_op_cleaned,
  roads_plot_points_fp_cleaned,
  roads_plot_points_sp_cleaned
)
