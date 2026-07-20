# R/access_to_care.R
#
# Access-to-care analysis (Tab 3): % of population within a walking-time threshold
# of an uploaded facility, population-weighted, per district. Shiny-free + testable.
#
# Approach (adapted from the Gambia hf-travel-time.R reference, which uses the
# public `traveltime` package instead of PATH-internal packages):
#   * walking friction surface (MAP 2020) + population grid are bundled (see
#     data-raw/prepare_access_layers.R), already on a common grid;
#   * travel time = traveltime::calculate_travel_time(friction, facility points);
#   * population-weighted % within threshold per district via terra::extract(exact).
#
# Compute is PROVINCE-TILED: each province is cropped (+ buffer) and solved on its
# own, then results are combined. This keeps the gdistance least-cost accumulation
# bounded (whole-country = a loop over provinces, not one national transition
# matrix). Minor edge effect at province borders, mitigated by the buffer.

# Load the bundled friction (walking + driving) + population rasters (same grid).
# `friction` is the walking surface (default); `drive` is the motorised surface.
load_access_layers <- function(extdata_dir = file.path("inst", "extdata")) {
  walk_path  <- file.path(extdata_dir, "zambia_friction_walk.tif")
  drive_path <- file.path(extdata_dir, "zambia_friction_drive.tif")
  pop_path   <- file.path(extdata_dir, "zambia_pop_1km.tif")
  if (!all(file.exists(c(walk_path, drive_path, pop_path)))) {
    stop("Bundled access layers not found in ", extdata_dir,
         "\nRun data-raw/prepare_access_layers.R first.")
  }
  list(friction = terra::rast(walk_path), drive = terra::rast(drive_path),
       pop = terra::rast(pop_path))
}

# Travel time (minutes) for one cropped tile from the given facility points.
.tile_travel_time <- function(friction_tile, facilities_in_tile) {
  if (nrow(facilities_in_tile) == 0) {
    tt <- terra::setValues(friction_tile, Inf)   # no facility near -> unreachable
    names(tt) <- "tt"
    return(tt)
  }
  # Pass a 2-column data.frame (x, y); traveltime::calculate_travel_time does
  # points[, 1:2], which drops to a vector (and errors) for a single-row matrix
  # or SpatVector — a data.frame keeps its dimensions.
  pts <- data.frame(x = facilities_in_tile$lon, y = facilities_in_tile$lat)
  tt <- traveltime::calculate_travel_time(friction_tile, pts)
  # calculate_travel_time can return a subtly different CRS string than the
  # friction/pop grid; realign so the c(tt, pop) stack doesn't warn/misalign.
  terra::crs(tt) <- terra::crs(friction_tile)
  names(tt) <- "tt"
  tt
}

# Population-weighted access stats for the districts in `districts` (an sf with
# `province` + `district`), using the uploaded `facilities` (data.frame with
# lon/lat) as the travel-time sources. Returns the districts sf with added
# columns: population_total, pct_within (within threshold_min), avg_travel_time_min.
access_within_threshold <- function(facilities, districts, friction, pop,
                                     threshold_min = 60, buffer_deg = 0.25,
                                     progress = NULL) {
  districts <- sf::st_transform(districts, 4326)
  facilities <- facilities[!is.na(facilities$lon) & !is.na(facilities$lat), ,
                           drop = FALSE]
  provs <- sort(unique(districts$province))

  per_prov <- lapply(seq_along(provs), function(k) {
    p  <- provs[k]
    if (is.function(progress)) progress(k / length(provs), p)
    pd <- districts[districts$province == p, ]
    e  <- terra::ext(terra::vect(pd)) + buffer_deg

    fr <- terra::crop(friction, e)
    po <- terra::crop(pop, e)
    fac_in <- facilities[
      facilities$lon >= e$xmin & facilities$lon <= e$xmax &
      facilities$lat >= e$ymin & facilities$lat <= e$ymax, , drop = FALSE]

    tt  <- .tile_travel_time(fr, fac_in)
    stk <- c(tt, po); names(stk) <- c("tt", "pop")

    ex <- terra::extract(stk, terra::vect(pd), exact = TRUE, ID = TRUE)
    ex <- dplyr::as_tibble(ex) |>
      dplyr::rename(did = ID, cov = fraction) |>
      dplyr::mutate(w = pop * cov,
                    within = is.finite(tt) & tt <= threshold_min)

    summ <- ex |>
      dplyr::group_by(did) |>
      dplyr::summarise(
        population_total = sum(w, na.rm = TRUE),
        denom = sum(w[is.finite(tt)], na.rm = TRUE),
        pct_within = 100 * sum(w[within], na.rm = TRUE) /
          sum(w[is.finite(tt)], na.rm = TRUE),
        avg_travel_time_min = sum((tt * w)[is.finite(tt)], na.rm = TRUE) /
          sum(w[is.finite(tt)], na.rm = TRUE),
        .groups = "drop"
      )

    pd$population_total    <- summ$population_total[match(seq_len(nrow(pd)), summ$did)]
    pd$pct_within          <- summ$pct_within[match(seq_len(nrow(pd)), summ$did)]
    pd$avg_travel_time_min <- summ$avg_travel_time_min[match(seq_len(nrow(pd)), summ$did)]
    # No reachable cells (no facilities in tile) -> 0% within, NA mean.
    pd$pct_within[is.na(pd$pct_within)] <- 0
    pd
  })

  do.call(rbind, per_prov)
}

# Per-district table (geometry dropped) for CSV export.
access_summary_table <- function(access_sf, threshold_min) {
  tbl <- sf::st_drop_geometry(access_sf)
  pct_col <- paste0("pct_within_", threshold_min, "min")
  tbl[[pct_col]] <- round(tbl$pct_within, 1)
  tbl$avg_travel_time_min <- round(tbl$avg_travel_time_min, 1)
  tbl$population_total <- round(tbl$population_total)
  tbl[, c("province", "district", "population_total",
          pct_col, "avg_travel_time_min")]
}

# Static choropleth of % population within the threshold, by district.
make_access_map <- function(access_sf, threshold_min, provinces = NULL,
                            mode = "walk") {
  p <- ggplot2::ggplot(access_sf) +
    ggplot2::geom_sf(ggplot2::aes(fill = pct_within), colour = "white",
                     linewidth = 0.2)
  if (!is.null(provinces) && nrow(provinces) > 0) {
    p <- p + ggplot2::geom_sf(data = sf::st_geometry(provinces),
                              fill = NA, colour = "grey20", linewidth = 0.4)
  }
  p +
    ggplot2::scale_fill_viridis_c(
      option = "D", direction = 1, limits = c(0, 100), na.value = "grey90",
      name = paste0("% within\n", threshold_min, " min")
    ) +
    ggplot2::labs(
      title = paste0("Population within ", threshold_min,
                     " minutes' ", mode, " of a facility"),
      subtitle = "Population-weighted, by district"
    ) +
    ggplot2::theme_void(base_size = 13) +
    ggplot2::theme(
      legend.position = "right",
      plot.title = ggplot2::element_text(face = "bold")
    )
}

# Interactive (leaflet) version of the access choropleth.
make_access_leaflet <- function(access_sf, threshold_min, mode = "walk") {
  a <- sf::st_transform(access_sf, 4326)
  pal <- leaflet::colorNumeric("viridis", domain = c(0, 100), na.color = "grey90")
  popup <- sprintf(
    "<b>%s</b> (%s)<br/>%.1f%% within %d min %s<br/>Avg travel: %.0f min<br/>Pop: %s",
    a$district, a$province, a$pct_within, threshold_min, mode,
    a$avg_travel_time_min, format(round(a$population_total), big.mark = ","))
  leaflet::leaflet(a) |>
    leaflet::addProviderTiles("CartoDB.Positron") |>
    leaflet::addPolygons(fillColor = ~pal(pct_within), fillOpacity = 0.8,
                         weight = 1, color = "#ffffff",
                         label = lapply(popup, htmltools::HTML)) |>
    leaflet::addLegend(position = "bottomright", pal = pal, values = c(0, 100),
                       title = paste0("% within ", threshold_min, " min"),
                       opacity = 0.9)
}
