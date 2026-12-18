## Download data sets to local machine -------------------------------------------------------

# RACEBASE tables to query
locations <- c(
  ## General Tables of data (racebase)
  "RACEBASE.HAUL",
  "RACEBASE.CATCH",
  "GAP_TAXONOMY.TAXONOMIC_CLASSIFICATION",
  "GAP_TAXONOMY.TAXONOMIC_CHANGES",
  ## Race Data tables
  #"RACE_DATA.RACE_SPECIES_CODES",
  "RACE_DATA.V_CRUISES"
)



if (!dir.exists("data/oracle")) dir.create("data/oracle", recursive = TRUE)

for (loc in locations) {
  message("Downloading ", loc)
  filename <- tolower(gsub("\\.", "-", loc))
  df <- RODBC::sqlQuery(channel, paste0("SELECT * FROM ", loc))
  readr::write_csv(df, here::here("data", "oracle", paste0(filename, ".csv")))
}

