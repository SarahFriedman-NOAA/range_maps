# run.R ---------------------------------------------------------------------
# Master script: loads packages, (optionally) downloads data from Oracle,
# cleans it, and generates species range maps.
#
# Pipeline:
#   functions.R            helper functions + Alaska map/shapefile objects
#   00_download_data.R     pull tables from Oracle -> data/oracle/*.csv
#   01_clean_data.R        build the `catch` table (one row per species x haul)
#   02_plot_ranges.R  build and save one range map per species
#
# Run from the project root: the scripts use relative paths ("code/...",
# "data/...", "output/...").


## Load packages ----------------------------------------------------------

pkg <- c(
  "tidyverse",
  "RODBC",
  "here",
  "janitor",
  "getPass",
  "reshape",
  "rgbif",     # replaces ridigbio (includes iDigBio records via GBIF)
  "sf",
  "dbscan",
  "maps",
  "mapproj"
)

# Load each package, installing it first if it is missing
for (p in pkg) {
  if (!require(p, character.only = TRUE)) {
    install.packages(p)
    require(p, character.only = TRUE)
  }
}
rm(p, pkg)


## Settings ---------------------------------------------------------------

# TRUE  = reuse the CSVs already saved in data/ (skip the Oracle download)
# FALSE = re-download everything from Oracle
load_cached_data <- TRUE


# Which species guide to make range maps for:
#   "fish"    = ../species_info.csv; maps saved as output/<Genus_species>.png
#   "inverts" = ../invert_species_info_2020.xlsx; maps saved as
#               output/<volume>/<tax_group>/<species_code>.png
guide_type <- "fish" 


## Load helper functions --------------------------------------------------

source("code/functions.R")


## Download and wrangle Oracle data ---------------------------------------

# Download if there is no data folder yet, or if a fresh download was requested
if (!file.exists("data/oracle/") | !load_cached_data) {
  channel <- gapindex::get_connected()
  source("code/00_download_data.R")
}

source("code/01_clean_data.R")


## Generate range maps ----------------------------------------------------

source("code/02_plot_ranges.R")