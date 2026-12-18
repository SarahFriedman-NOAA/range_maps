# 01_clean_data.R -----------------------------------------------------------
# Combine cruise, haul, catch and taxonomy data into one `catch` table, keeping
# only groundfish survey hauls from 2000 onward.
#
# Reads:   CSVs in data/oracle/ (from 00_download_data.R) and ../species_info.csv
# Creates: cruise, haul, guide_species, species_codes, catch, survey_def_ids, rm_bits


## Settings ---------------------------------------------------------------

# Groundfish surveys to keep (survey definition IDs)
survey_def_ids <- c(
  "AI" = 52, "GOA" = 47, "EBS" = 98,
  "BSS" = 78, "NBS" = 143
)

# Text patterns indicating a record is not strictly a species (life stages,
# eggs, hybrids, groups, unidentified, etc.). Collapsed into a single regex
# pattern with "| " between the terms.
rm_bits <- paste0(c(
  " \\(adult\\)", " \\(juvenile\\)", "egg case", " egg",
  " hybrid", "larvae", "larva", " tubes", " group", "unid\\."
), collapse = "|")


## Read and filter the source tables --------------------------------------

# Cruises: surveys of interest, 2000 onward
cruise <- read_csv("data/oracle/race_data-v_cruises.csv") %>%
  janitor::clean_names() %>%
  dplyr::filter(year >= 2000 & survey_definition_id %in% survey_def_ids) %>%
  dplyr::select(year, survey_definition_id, cruisejoin, region, cruise, cruise_id, vessel_id)

# Hauls: only hauls flagged as valid abundance hauls
haul <- read_csv("data/oracle/racebase-haul.csv") %>%
  janitor::clean_names() %>%
  dplyr::filter(abundance_haul == "Y") %>%
  dplyr::select(cruisejoin:haul, start_latitude, start_longitude, depth = bottom_depth)

if(guide_type == "fish"){
  # Species we want range maps for
  guide_species <- read_csv("data/species_info.csv")
} else {
  guide_species <- readxl::read_excel("data/invert_species_info_2020.xlsx") %>%
    janitor::clean_names()
}

# Taxonomy: keep active, species-level records that aren't flagged by
# `rm_bits`, plus any species listed in guide_species regardless of those
# criteria
taxonomic_classification <- readr::read_csv("data/oracle/gap_taxonomy-taxonomic_classification.csv") %>%
  janitor::clean_names() %>%
  dplyr::filter(active == 1)

species_codes <- taxonomic_classification %>%
  dplyr::filter(id_rank == "species" & !grepl(rm_bits, species_name) | species_code %in% guide_species$species_code) %>%
  dplyr::select(species_code, species_name, id_rank,
                family = family_taxon, order = order_taxon, class = class_taxon)


taxonomic_changes <- readr::read_csv("data/oracle/gap_taxonomy-taxonomic_changes.csv") %>%
  janitor::clean_names()


# including taxonomic changes table so species codes aren't dropped through time due to taxonomic reshuffling
code_changes <- taxonomic_changes %>%
  # dplyr::filter(grepl("change taxon code", action)) %>%
  dplyr::select(old_species_name:new_species_code) %>%
  dplyr::left_join(taxonomic_classification, by = c("new_species_code" = "species_code")) %>%
  dplyr::select(species_name = old_species_name, everything(), -new_species_name, -species_name) %>%
  tidyr::pivot_longer(old_species_code:new_species_code, values_to = "species_code") %>%
  dplyr::select(-name) 

classy <- unique(rbind(taxonomic_classification, code_changes)) %>%
  mutate(species_name = str_remove(species_name, " \\(.+$"))


## Build the catch table --------------------------------------------------

# One row per species per haul, with location, depth and taxonomy
catch <- read_csv("data/oracle/racebase-catch.csv") %>%
  janitor::clean_names() %>%
  dplyr::select(-c(weight, number_fish, subsample_code)) %>%
  # attach cruise and haul information
  dplyr::inner_join(cruise, by = join_by(cruisejoin, region, cruise)) %>%
  dplyr::inner_join(haul, by = join_by(cruisejoin, hauljoin, region, vessel, cruise, haul)) %>%
  # attach species names and taxonomy
  dplyr::left_join(species_codes, by = join_by(species_code)) %>%
  dplyr::select(species_name, species_code, family:class, year, cruise, vessel, haul,
                region,
                lat = start_latitude, lon = start_longitude, depth
  ) %>%
  dplyr::arrange(order, family, species_name) %>%
  # count records per species, then drop records with no species name
  dplyr::group_by(species_code) %>%
  dplyr::add_count(name = "n_records") %>%
  dplyr::filter(n_records > 0 & !is.na(species_name))