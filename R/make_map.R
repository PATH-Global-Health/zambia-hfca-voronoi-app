# R/make_map.R
#
# HFCA incidence map, reusing the batch script's ggplot recipe so the interactive
# map is visually identical to the report maps (02_voronoi-shapefiles.R):
# inc_zone fill with zone_colours (drop = FALSE so all zones show in the legend),
# thin polygon borders, district lines, white-then-black province outlines,
# theme_void, "Cases per 1,000" legend title.
#
# zone_colours / zone_levels come from R/voronoi.R.

make_hfca_map <- function(v_result, provinces = NULL, districts = NULL,
                          facilities = NULL, title = NULL) {
  p <- ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = v_result, ggplot2::aes(fill = inc_zone),
      colour = "#33333340", linewidth = 0.1, show.legend = TRUE
    )

  if (!is.null(districts) && nrow(districts) > 0) {
    p <- p + ggplot2::geom_sf(
      data = sf::st_geometry(districts),
      fill = "transparent", linewidth = 0.35, colour = "#33333350"
    )
  }
  if (!is.null(provinces) && nrow(provinces) > 0) {
    p <- p +
      ggplot2::geom_sf(data = sf::st_geometry(provinces),
                       fill = "transparent", linewidth = 1.2, colour = "white") +
      ggplot2::geom_sf(data = sf::st_geometry(provinces),
                       fill = "transparent", linewidth = 0.4, colour = "black")
  }
  if (!is.null(facilities) && nrow(facilities) > 0) {
    p <- p + ggplot2::geom_point(
      data = facilities, ggplot2::aes(x = lon, y = lat),
      shape = 21, size = 1.5, stroke = 0.4, colour = "white", fill = "#1B7A3E"
    )
  }

  p <- p +
    ggplot2::scale_fill_manual(
      "Cases per 1,000", values = zone_colours,
      limits = zone_levels, drop = FALSE,   # always show every zone in the legend
      guide = ggplot2::guide_legend(reverse = FALSE)
    ) +
    ggplot2::theme_void(base_size = 14) +
    ggplot2::theme(
      legend.position = "right",
      legend.text  = ggplot2::element_text(size = 12),
      legend.title = ggplot2::element_text(size = 13, face = "bold")
    )

  if (!is.null(title)) p <- p + ggplot2::labs(title = title)
  p
}

# ── Interactive (leaflet) HFCA incidence map ──────────────────────────────────
# Same incidence palette as the static map, an optional toggleable facility-points
# layer, and a legend that always shows the full zone palette (even empty zones).
make_leaflet_map <- function(v_result, provinces = NULL, districts = NULL,
                             facilities = NULL) {
  v <- v_result
  # Ordered factor + direct hex lookup so every polygon gets its correct zone
  # colour (no lexicographic mis-sort of "200 - 499" vs "50 - 199").
  v$inc_zone <- factor(as.character(v$inc_zone), levels = zone_levels, ordered = TRUE)
  fill_cols  <- unname(zone_colours[as.character(v$inc_zone)])
  fill_cols[is.na(fill_cols)] <- "#ffffff"
  uids <- vapply(v$org_unit_uid, function(u) paste(u, collapse = ", "), character(1))
  short <- function(x) ifelse(nchar(x) > 60, paste0(substr(x, 1, 60), "…"), x)

  # Header = facility name(s) when the upload supplied them; else the id(s).
  header <- short(uids)
  if (!is.null(facilities) && "name" %in% names(facilities)) {
    lk <- stats::setNames(facilities$name, facilities$org_unit_uid)
    header <- short(vapply(v$org_unit_uid, function(u) {
      nm <- lk[as.character(u)]; nm <- nm[!is.na(nm)]
      if (length(nm) && any(nm != as.character(u))) paste(unique(nm), collapse = ", ")
      else paste(u, collapse = ", ")
    }, character(1)))
  }

  popup <- sprintf(
    paste0("<b>%s</b><br/>ID: %s<br/>%s, %s<br/>Cases: %s<br/>Catchment pop: %s",
           "<br/>Cases per 1,000: %s<br/>Zone: %s"),
    header, short(uids), v$geo_district, v$geo_province,
    format(v$total_cases, big.mark = ","), format(v$catchment_pop, big.mark = ","),
    round(v$cases_per_1000, 1), as.character(v$inc_zone)
  )

  m <- leaflet::leaflet(v) |>
    leaflet::addProviderTiles("CartoDB.Positron") |>
    leaflet::addPolygons(
      fillColor = fill_cols, fillOpacity = 0.8,
      weight = 0.4, color = "#33333355",
      label = lapply(popup, htmltools::HTML), group = "HFCA incidence"
    )

  if (!is.null(districts) && nrow(districts) > 0) {
    m <- m |> leaflet::addPolylines(data = sf::st_geometry(districts),
                                    color = "#333333", weight = 1, opacity = 0.5)
  }
  if (!is.null(provinces) && nrow(provinces) > 0) {
    m <- m |> leaflet::addPolylines(data = sf::st_geometry(provinces),
                                    color = "#000000", weight = 2, opacity = 0.8)
  }

  overlay <- "HFCA incidence"
  if (!is.null(facilities) && nrow(facilities) > 0) {
    m <- m |> leaflet::addCircleMarkers(
      data = facilities, lng = ~lon, lat = ~lat,
      radius = 3, weight = 1, color = "#1B7A3E",
      fillColor = "#1B7A3E", fillOpacity = 0.7,
      label = ~name, group = "Facilities"
    )
    overlay <- c(overlay, "Facilities")
  }

  m <- m |>
    leaflet::addLegend(position = "bottomright",
                       colors = unname(zone_colours), labels = zone_levels,
                       title = "Cases per 1,000", opacity = 0.9) |>
    leaflet::addLayersControl(
      overlayGroups = overlay,
      options = leaflet::layersControlOptions(collapsed = FALSE)
    )

  # Facility points off by default — toggle on via the layers control.
  if (!is.null(facilities) && nrow(facilities) > 0) {
    m <- m |> leaflet::hideGroup("Facilities")
  }
  m
}

# ── Interactive preview of uploaded facility locations, coloured by QA status ──
# Lets users zoom and click each facility to investigate before tessellating.
# Expects a cleaning_review table (from run_upload_qa); districts is optional for
# context outlines.
QA_STATUS_LEVELS <- c("Retained", "Snapped inside boundary",
                      "Admin mismatch", "Dropped")
QA_STATUS_COLOURS <- c("Retained" = "#1B7A3E",
                       "Snapped inside boundary" = "#F08A24",
                       "Admin mismatch" = "#7B5EA7",
                       "Dropped" = "#D7263D")

qa_status <- function(cleaning_decision) {
  ifelse(grepl("^Dropped", cleaning_decision), "Dropped",
    ifelse(grepl("snap", cleaning_decision, ignore.case = TRUE), "Snapped inside boundary",
      ifelse(grepl("mismatch", cleaning_decision, ignore.case = TRUE), "Admin mismatch",
             "Retained")))
}

make_qa_facility_map <- function(cleaning_review, districts = NULL) {
  cr <- cleaning_review[!is.na(cleaning_review$lon) & !is.na(cleaning_review$lat), ]
  cr$qa_status <- factor(qa_status(cr$cleaning_decision), levels = QA_STATUS_LEVELS)
  cr$popup <- sprintf(
    "<b>%s</b><br/>%s<br/>%s, %s<br/>Cases: %s · Catchment pop: %s",
    cr$name, cr$cleaning_decision, cr$reported_district, cr$reported_province,
    format(cr$total_cases, big.mark = ","), format(cr$catchment_pop, big.mark = ",")
  )

  m <- leaflet::leaflet(cr) |>
    leaflet::addProviderTiles("CartoDB.Positron")
  if (!is.null(districts) && nrow(districts) > 0) {
    m <- m |> leaflet::addPolylines(data = sf::st_geometry(districts),
                                    color = "#888888", weight = 1, opacity = 0.5)
  }
  for (status in QA_STATUS_LEVELS) {
    points <- cr[cr$qa_status == status, ]
    if (nrow(points)) {
      m <- m |> leaflet::addCircleMarkers(
        data = points, lng = ~lon, lat = ~lat, radius = 4, weight = 1, stroke = TRUE,
        color = "#333333", fillColor = QA_STATUS_COLOURS[[status]], fillOpacity = 0.85,
        label = lapply(points$popup, htmltools::HTML), group = status
      )
    }
  }
  m |>
    leaflet::addLayersControl(
      overlayGroups = QA_STATUS_LEVELS,
      options = leaflet::layersControlOptions(collapsed = FALSE)
    ) |>
    leaflet::addLegend(position = "bottomright",
                       colors = unname(QA_STATUS_COLOURS), labels = QA_STATUS_LEVELS,
                       title = "Facility QA status", opacity = 0.9)
}
