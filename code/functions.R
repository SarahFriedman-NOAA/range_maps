# functions.R ---------------------------------------------------------------
# Helper functions and map objects used by the range-map scripts.
# Sourced by run.R before anything else.
#
# Defines:
#   get_group_codes() species codes for every survey species in a taxon group
#   getLevel()        density threshold that encloses a given share of the data
#   remove_outliers() drop spatial outliers using DBSCAN clustering
#   make_contours()   kernel density grid + contour level for a species
#   get_region()      assign observations to Alaska regions
#   world2, wrld2     world map layers (Pacific-centered, longitude 0-360)
#   ak_shp            Alaska region polygons (EPSG:3338)


## Taxonomy helpers -------------------------------------------------------

# Get the species codes for every survey species within a taxonomic group.
# Used mainly for inverts, where a guide entry can be a whole group (e.g. a
# genus or family) rather than a single species.
#
#   group:     name of the species or taxon group
#   rank:      rank of `group` ("species", "genus", "family", ...);
#              subspecies are treated as species
#   tax_table: taxonomy table with a `<rank>_taxon` column for each rank plus
#              species_name, species_code and survey_species (see `classy`)
#
# Returns a sorted vector of unique species codes, or NA if `group` is NA (or
# if `rank` is NA and the group isn't "Limpet").
get_group_codes <- function(group, rank, tax_table) {
  if(is.na(group)) return(NA)
  tt <- tax_table
  
  rank <- ifelse(rank == "subspecies", "species", rank)
  if (rank != "species" | is.na(rank)) {
    if(grepl(" ", group)) group <- stringr::str_extract(group, "^\\w+")
    col <- paste0(rank, "_taxon")
    
    if(group == "Limpet"){
      out <- tt$species_code[tt$infraorder_taxon == "Patellogastropoda" |
                               tt$family_taxon == "Fissurellidae"]
      
    } else {
      if(is.na(rank)) return(NA)
      out <- tt$species_code[tt[eval(col)] == eval(group) & tt$survey_species == 1]
    }
    
  } else {
    out <- tt$species_code[tt$species_name == eval(group) & tt$survey_species == 1]
  }
  out <- sort(unique(out[!is.na(out)]))
  out
}



## Density helpers --------------------------------------------------------

# Estimate the density value ("break point") that bounds the area containing
# `prob` of the data, based on a 2D kernel density estimate of x and y.
getLevel <- function(x, y, prob) {
  kk <- MASS::kde2d(x, y)
  dx <- diff(kk$x[1:2]) # grid cell width
  dy <- diff(kk$y[1:2]) # grid cell height
  sz <- sort(kk$z)      # density values, lowest to highest
  
  # Cumulative probability mass as you move from lowest to highest density.
  # The density where this equals (1 - prob) is the level above which `prob`
  # of the mass lies.
  c1 <- cumsum(sz) * dx * dy
  approx(c1, sz, xout = 1 - prob)$y
}


# Remove spatial outliers from a dataset (needs `lon` and `lat` columns).
# Points are clustered with DBSCAN; points that don't belong to any cluster
# (cluster 0 = "noise") are dropped. The clustering parameters get looser for
# smaller datasets: eps is the search radius (in lon/lat degrees) and mpts is
# the minimum number of points needed to form a cluster.
# Data with 3 or fewer rows, or data where every point would be removed, is
# returned unchanged.
remove_outliers <- function(data) {
  n <- nrow(data)
  
  if (n > 3) {
    eps <- case_when(
      n >= 1000 ~ 2,
      n >= 150 & n < 1000 ~ 3,
      TRUE ~ 6
    )
    
    mpts <- case_when(
      n >= 1000 ~ 20,
      n >= 150 & n < 1000 ~ 10,
      TRUE ~ 5
    )
    
    clustering <- dbscan::dbscan(data[, c("lon", "lat")],
                                 eps = eps, minPts = mpts, borderPoints = FALSE
    )
    
    # Keep only points assigned to a cluster
    out <- data %>%
      dplyr::mutate(
        cluster = clustering$cluster,
        outlier = ifelse(cluster == 0, T, F)
      ) %>%
      dplyr::filter(!outlier)
    
    # If everything was flagged as an outlier, keep the original data
    if (nrow(out) == 0) {
      out <- data
    }
  } else {
    out <- data
  }
  
  out
}


# Generate species contours for a map (needs `lon` and `lat` columns).
# Returns a list of:
#   [[1]] long-format kernel density grid (x, y, density)
#   [[2]] density level to draw the contour at (see getLevel())
# `ff` is how far (in degrees) the density grid extends beyond the data.
make_contours <- function(data, ff = 10) {
  kk2 <- MASS::kde2d(data$lon, data$lat,
                     lims = c(
                       c(min(data$lon) - ff, max(data$lon) + ff),
                       c(min(data$lat) - ff, max(data$lat) + ff)
                     )
  )
  dimnames(kk2$z) <- list(kk2$x, kk2$y)
  dd <- reshape::melt(kk2$z)
  
  # Share of the data the contour should enclose; smaller samples get a
  # tighter contour, larger samples a wider one
  perc <- case_when(
    nrow(data) < 10 ~ 0.8,
    nrow(data) >= 100 & nrow(data) <= 1000 ~ 0.95,
    nrow(data) > 1000 ~ 0.98,
    nrow(data) < 100 ~ 0.92
  )
  br <- getLevel(data$lon, data$lat, perc)
  
  return(list(dd, br))
}


## Map elements and shape files -------------------------------------------

# World map used as the land background in range plots
# (Pacific-centered so the Aleutians and Bering Sea aren't split at 180 degrees)
world2 <- ggplot2::map_data("world2", wrap = c(40, 400)) %>%
  dplyr::filter(region %in% c("Russia", "USA", "Canada"))
wrld2 <- sf::st_as_sf(maps::map("world2", plot = F, fill = T))


# Shape files for the Alaska regions.
# Shapes were made using https://geojson.io/#new&map=3.63/56.05/-166.44

# Current region polygons.
# NOTE: region names are assigned by position, so this vector must match the
# order of the polygons in the shapefile. If the shapefile changes, update it.
raw_shps <- sf::read_sf("data/AK_regional_maps5/")
ak_shp <- sf::st_cast(sf::st_sf(raw_shps), "POLYGON") %>%
  dplyr::mutate(region = c(
    "n_ebs", "ai3", "se_goa", "goa", "kodiak",
    "ai5", "ai4", "ai2", "ai1", "stlaw", "nbs",
    "s_slope", "n_slope", "s_ebs", "pribs", "stmat"
  )) %>%
  sf::st_transform(crs = "EPSG:3338") # Alaska Albers projection


# Assign each observation to a region in Alaska.
# `x` needs `lat` and `lon` columns (lon on a 0-360 scale).
# Returns a vector of region names (see ak_shp), one per row of `x`.
# get_region <- function(x) {
#   # Convert to an sf object: shift lon to -180/180, then project to match ak_shp
#   tmp <- x %>%
#     dplyr::select(lat, lon) %>%
#     dplyr::mutate(long = ifelse(lon > 180, lon - 360, lon)) %>%
#     sf::st_as_sf(coords = c("long", "lat"), crs = "WGS84") %>%
#     sf::st_transform(crs = "EPSG:3338")
#   
#   # Test the points against each region polygon in turn and record the
#   # region name for those that fall inside
#   res <- c()
#   for (j in 1:nrow(ak_shp)) {
#     p <- as.numeric(sf::st_intersects(tmp, ak_shp[j, ]))
#     res[p == 1] <- ak_shp$region[j]
#   }
#   return(res)
# }
get_region <- function(x) {
  tmp <- x %>%
    dplyr::select(lat, lon) %>%
    dplyr::mutate(long = ifelse(lon > 180, lon - 360, lon)) %>%
    sf::st_as_sf(coords = c("long", "lat"), crs = "WGS84") %>%
    sf::st_transform(crs = "EPSG:3338")
  
  idx <- sf::st_intersects(tmp, ak_shp)
  purrr::map_chr(idx, ~ if (length(.x) == 0) NA_character_ else ak_shp$region[.x[1]])
}


# Pre-compute polygon vertices on a 0-360 longitude scale for fast ggplot2 rendering
ak_shp_df <- ak_shp %>%
  sf::st_transform(crs = sf::st_crs(wrld2)) %>%
  dplyr::group_by(region) %>%
  dplyr::reframe(coords = as.data.frame(sf::st_coordinates(geometry))) %>%
  tidyr::unnest(coords) %>%
  dplyr::mutate(
    lon = ifelse(X < 0, 360 + X, X),
    lat = Y
  )

# Apply sequential regional continuity rules to fill range gaps
apply_continuity_rules <- function(reg_plot) {
  on <- setNames(tidyr::replace_na(reg_plot$plot, FALSE), reg_plot$region)
  
  activate <- function(if_regions, min_n, turn_on) {
    if (sum(on[if_regions]) >= min_n) on[turn_on] <<- TRUE
  }
  
  # Bering Sea / Pribilofs / Islands
  activate("s_slope", 1, "pribs")
  activate("n_ebs", 1, "stmat")
  activate(c("nbs", "n_ebs"), 2, "stlaw")
  
  # Aleutian Islands (ai1-ai5)
  activate(c("ai1", "ai3"), 2, "ai2")
  activate(c("ai2", "ai5"), 2, c("ai3", "ai4"))
  activate(c("ai2", "ai4"), 2, "ai3")
  activate(c("ai3", "ai5", "s_slope"), 2, "ai4")
  activate(c("ai1", "s_slope"), 2, c("ai2", "ai3", "ai4"))
  
  # Aleutians <-> Gulf of Alaska
  activate(c("ai1", "goa"), 2, c("ai2", "ai3", "ai4", "ai5", "kodiak"))
  activate(c("s_slope", "goa", "ai3"), 2, "ai4")
  activate(c("s_ebs", "kodiak", "ai4"), 2, "ai5")
  activate(c("se_goa", "kodiak"), 2, "goa")
  
  # Preserve NA for regions that had no data and weren't switched on
  reg_plot$plot <- ifelse(is.na(reg_plot$plot) & !on[reg_plot$region], NA, on[reg_plot$region])
  reg_plot
}
