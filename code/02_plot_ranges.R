# 02_plot_ranges_beta.R -----------------------------------------------------
# Create a range map for each species in `guide_species` and save it as a PNG
# in output/.
#
# For each species:
#   1. remove spatial outliers and assign each point to an Alaska region
#   2. if there are fewer than 20 survey (GAP) points, supplement with
#      iDigBio records
#   3. shade the regions the species occurs in (or draw points if there are
#      too few observations for regions)
#   4. add the land background and save the plot
#
# Requires: catch, guide_species, rm_bits (01_clean_data.R) and
#           remove_outliers(), get_region(), ak_shp, wrld2, world2 (functions.R)


## Prep data --------------------------------------------------------------


if(guide_type == "fish"){
# One nested data frame of survey records per species
g <- guide_species %>%
  dplyr::select(species:family) %>%
  dplyr::left_join(catch, by = "species_code") %>%
  dplyr::select(
    species_name = species, common_name:species_code,
    family = family.x, year:n_records
  ) %>%
  # filter(species_name == "Stenobrachius nannochir") %>%
  # put longitudes on a 0-360 scale so the Bering Sea isn't split at 180
  dplyr::mutate(lon = ifelse(lon < 0, 360 + lon, lon)) %>%
  dplyr::filter(!is.na(lat) & !is.na(lon)) %>%
  group_by(species_code) %>%
  tidyr::nest()
} else {
  g <- guide_species %>%  
    dplyr::filter(!grepl("remove", audit)) %>% 
    dplyr::left_join(select(classy, species_code, id_rank), by = join_by(species_code)) %>%
    dplyr::mutate(group_codes = purrr::map2(species, id_rank, ~get_group_codes(.x, .y, classy))) %>% 
    tidyr::unnest(cols = c(group_codes), keep_empty = TRUE) %>% 
    mutate(group_codes = coalesce(group_codes, species_code)) %>%
    dplyr::left_join(catch, by = c("group_codes" = "species_code")) %>% 
    dplyr::select(
      species_name = species, species_code, volume,
      tax_group, lat, lon, region
    ) %>%
    dplyr::mutate(lon = ifelse(lon < 0, 360 + lon, lon)) %>% 
    dplyr::filter(!is.na(lat) & !is.na(lon)) %>%
    unique() %>% 
    dplyr::group_by(species_code) %>%
    tidyr::nest() %>%
    arrange(species_code) 
}


## Make a plot for each species -------------------------------------------

all_regions <- data.frame(region = unique(ak_shp$region))

plot_species_range <- function(df, species_code, guide_type) {
  spp <- gsub(" ", "_", df$species_name[[1]])
  message(spp)
  
  # Remove spatial outliers and assign Alaska regions
  gg <- remove_outliers(df) %>%
    dplyr::mutate(
      region = get_region(.),
      source = "gap"
    )
  
  if (!all(gg$species_name == gg$species_name[1])) {
    stop("Some data are not from the same species. Check species_code: ", species_code)
  }
  
  # Reproducible downsampling for very abundant species
  if (nrow(gg) > 5000) {
    set.seed(123)
    gg <- dplyr::slice_sample(gg, n = 3000)
  }
  
  # Supplement with GBIF (includes iDigBio) records if there are too few survey points
  if (nrow(gg) < 20 && !grepl(paste0(rm_bits, "|sp\\."), gg$species_name[1])) {
    gbif_res <- tryCatch(
      rgbif::occ_data(
        scientificName = gg$species_name[[1]],
        hasCoordinate = TRUE,
        decimalLatitude = "50,70",
        year = paste0("1901,", format(Sys.Date(), "%Y")),
        limit = 500,
        basisOfRecord = "PRESERVED_SPECIMEN"
      )$data,
      error = function(e) {
        warning("GBIF lookup failed for ", spp, ": ", conditionMessage(e))
        NULL
      }
    )
    
    if (!is.null(gbif_res) && nrow(gbif_res) > 0 &&
        all(c("decimalLongitude", "decimalLatitude") %in% names(gbif_res))) {
      idig <- gbif_res %>%
        dplyr::transmute(
          lon = round(decimalLongitude, 2),
          lat = round(decimalLatitude, 2)
        ) %>%
        dplyr::filter(complete.cases(.)) %>%
        dplyr::distinct() %>%
        dplyr::mutate(lon = ifelse(lon < 0, 360 + lon, lon)) %>%
        dplyr::filter(lat < 70, lat > 50, lon > 170, lon < 230)
      
      if (nrow(idig) > 0) {
        idig <- remove_outliers(idig) %>%
          dplyr::mutate(
            region = get_region(.),
            source = "gbif"
          ) %>%
          dplyr::filter(!is.na(region))
        
        gg <- dplyr::bind_rows(gg, idig)
      }
    }
  }
  
  if (nrow(gg) == 0 || all(is.na(gg$lat))) return(invisible(NULL))
  
  ## Build plot -----------------------------------------------------------
  
  p <- ggplot2::ggplot()
  
  if (nrow(gg) >= 15) {
    s <- gg %>%
      dplyr::group_by(region) %>%
      dplyr::mutate(perc = dplyr::n() / nrow(.)) %>%
      split(.$region) %>%
      lapply(remove_outliers)
    
    reg_plot <- dplyr::bind_rows(s) %>%
      dplyr::add_count(region) %>%
      dplyr::distinct(region, perc, n) %>%
      dplyr::mutate(plot = dplyr::case_when(
        n > 5 & perc > 0.1 ~ TRUE,
        n > 10 ~ TRUE,
        TRUE ~ FALSE
      )) %>%
      dplyr::full_join(all_regions, by = join_by(region)) %>%
      apply_continuity_rules()
    
    regions <- setNames(reg_plot$plot, reg_plot$region)
    regions <- regions[!is.na(regions)]
    
    # Draw all shaded regions in a single layer
    shaded_regions <- names(regions)[regions]
    if (length(shaded_regions) > 0) {
      p <- p + ggplot2::geom_polygon(
        data = dplyr::filter(ak_shp_df, region %in% shaded_regions),
        ggplot2::aes(x = lon, y = lat, group = region),
        fill = "#1c62a5", col = "#1c62a5", lwd = 0.5
      )
    }
    
    # Draw all sparse-region GAP points in a single layer
    point_regions <- names(regions)[!regions]
    if (length(point_regions) > 0) {
      pts_df <- dplyr::bind_rows(s[point_regions]) %>%
        dplyr::filter(source == "gap")
      if (nrow(pts_df) > 0) {
        p <- p + ggplot2::geom_point(
          data = pts_df, ggplot2::aes(x = lon, y = lat),
          cex = 4, col = "grey10", alpha = 0.8
        )
      }
    }
  }
  
  # Land background
  p <- p + ggplot2::geom_polygon(
    data = world2, ggplot2::aes(x = long, y = lat, group = group),
    col = "grey70", fill = "grey93", lwd = 0.3
  )
  
  # Plot GAP data as points if too few obs for regional polygons
  if (nrow(gg) < 15) {
    p <- p + ggplot2::geom_point(
      data = dplyr::filter(gg, source == "gap"),
      ggplot2::aes(x = lon, y = lat),
      cex = 4, col = "grey10", alpha = 0.8
    )
  }
  
  p <- p +
    ggplot2::coord_map(ylim = c(50, 70), xlim = c(170, 230)) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      plot.margin = grid::unit(c(0, 0, 0, 0), "null"),
      panel.spacing = grid::unit(c(0, 0, 0, 0), "null"),
      axis.ticks.length = grid::unit(0, "pt")
    )
  
  ## Save plot ------------------------------------------------------------
  
  if (guide_type == "fish") {
    out_dir <- "output"
    out_file <- file.path(out_dir, paste0(spp, ".png"))
  } else {
    out_dir <- file.path("output", gg$volume[1], gg$tax_group[1])
    out_file <- file.path(out_dir, paste0(species_code, ".png"))
  }
  
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  ggplot2::ggsave(filename = out_file, plot = p, dpi = 600, bg = "transparent")
}

## Run for all species ----------------------------------------------------

# # plot a single species
# plot_species_range(g$data[[1]], g$species_code[[1]], guide_type)

purrr::walk2(g$data, g$species_code, plot_species_range, guide_type = guide_type)
