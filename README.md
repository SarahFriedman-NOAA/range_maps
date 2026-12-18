# Alaska Species Range Maps

This R pipeline generates range maps for Alaska marine fish and invertebrate species using NOAA AFSC Groundfish Assessment Program (GAP) bottom trawl survey data (2000–present), supplemented with GBIF occurrence records for data-sparse species.

## Project Structure

``` text
.
├── run.R                       # Master script: loads packages, sets options, runs pipeline
├── code/
│   ├── functions.R             # Helper functions (taxonomy, DBSCAN outlier removal, spatial joins, continuity rules)
│   ├── 00_download_data.R      # Queries Oracle (RACEBASE / GAP_TAXONOMY / RACE_DATA) and caches CSVs
│   ├── 01_clean_data.R         # Filters cruises/hauls, resolves taxonomic changes, builds `catch` table
│   └── 02_plot_ranges.R        # Generates and saves PNG range maps for each species
├── data/
│   ├── oracle/                 # Cached Oracle tables (created by 00_download_data.R)
│   └── AK_regional_maps5/      # Shapefiles for the 16 Alaska survey regions
└── output/                     # Generated range map PNGs (created automatically)
```

## Requirements

- **R** (4.1+ recommended)
- **CRAN packages** (automatically installed by `run.R` if missing): `tidyverse`, `RODBC`, `here`, `janitor`, `getPass`, `reshape`, `rgbif`, `sf`, `dbscan`, `maps`, `mapproj`, `readxl`
- **Internal package** (required only when downloading fresh data from Oracle): `gapindex` (used via `gapindex::get_connected()`)

## Usage

1.  Open the project with the **project root** as your working directory.

2.  Configure the two settings in `run.R`:

    - `load_cached_data`:
      - `TRUE` — reuse CSVs already saved in `data/oracle/` (skips Oracle download).
      - `FALSE` — connect to Oracle via `gapindex::get_connected()` and refresh local CSVs.
    - `guide_type`:
      - `"fish"` — reads `../species_info.csv` and saves maps to `output/<Genus_species>.png`.
      - `"inverts"` — reads `../invert_species_info_2020.xlsx` and saves maps to `output/<volume>/<tax_group>/<species_code>.png`.

3.  Run the master script:

    ``` r
    source("run.R")
    ```

## Pipeline Overview

1.  **Data Download (`code/00_download_data.R`)** Pulls `RACEBASE.HAUL`, `RACEBASE.CATCH`, `GAP_TAXONOMY.TAXONOMIC_CLASSIFICATION`, `GAP_TAXONOMY.TAXONOMIC_CHANGES`, and `RACE_DATA.V_CRUISES` from Oracle and writes them to `data/oracle/`.

2.  **Data Cleaning (`code/01_clean_data.R`)**

    - Filters cruises to groundfish surveys (`AI`, `GOA`, `EBS`, `BSS`, `NBS`) from 2000 onward and valid abundance hauls (`abundance_haul == "Y"`).
    - Filters out non-species records (eggs, larvae, hybrids, unidentified taxa, etc.) unless explicitly listed in the guide species table.
    - Incorporates `TAXONOMIC_CHANGES` so historical species codes are preserved across taxonomic updates.
    - Joins cruise, haul, catch, and taxonomy tables into a single `catch` dataset.

3.  **Range Mapping (`code/02_plot_ranges.R`)** For each species in `guide_species`:

    - **Outlier removal:** Drops spatial outliers using DBSCAN clustering (`remove_outliers()`).
    - **Region assignment:** Maps coordinates to 16 Alaska regions (`get_region()`).
    - **Downsampling:** Caps very abundant species (\>5,000 points) to a reproducible random sample of 3,000 points.
    - **GBIF supplementation:** If fewer than 20 GAP survey records exist (and the taxon is a true species), queries `rgbif::occ_data()` (post-1900 records within 50–70°N, 170–230°E) to supplement regional presence.
    - **Polygon shading & continuity:** Species with $\ge 15$ total records have regions shaded when a region has $>10$ points (or $>5$ points and $>10\%$ of total records). Sequential continuity rules (`apply_continuity_rules()`) fill intermediate regional gaps. Regions with too few points (or species with $<15$ total records) are plotted as GAP survey points instead.
    - **Export:** Saves 600 DPI transparent-background PNGs on a Pacific-centered (0–360° longitude) projection.
