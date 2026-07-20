# R/tessellate.R
#
# Glue between the QA engine and the lifted Voronoi core, plus the per-polygon
# merge annotation (Phase 4 of the merge-flag work). Shiny-free and namespaced.
#
# Naming seam: the QA facility table uses canonical province/district (= spatial
# admin, decision 1). The verbatim core (R/voronoi.R) reads geo_province /
# geo_district and coords x/y, so we rename here. The resulting v_result carries
# the geo_* schema that matches voronoi_2025_complete.rds.

# Build the case_data the core expects (geo_* names, x/y coords).
.to_case_data <- function(facilities) {
  facilities |>
    dplyr::transmute(
      org_unit_uid  = org_unit_uid,
      x             = lon,
      y             = lat,
      total_cases   = total_cases,
      catchment_pop = catchment_pop,
      geo_province  = province,
      geo_district  = district
    )
}

# Tessellate a cleaned facility table within the given (scoped) districts.
#   clip = "district"  : tessellate per district, clip each cell to its district
#                        (matches the SNT pipeline; default).
#   clip = "selection" : tessellate all in-scope facilities together, clip to the
#                        outer boundary of the selection (catchments may cross
#                        district lines).
# Returns an sf v_result (or NULL if there is nothing to tessellate).
run_tessellation <- function(facilities, districts, min_dist = 0,
                             clip = c("district", "selection")) {
  clip <- match.arg(clip)
  if (nrow(facilities) == 0 || nrow(districts) == 0) return(NULL)

  v <- if (clip == "selection") {
    tessellate_to_selection(facilities, districts, min_dist = min_dist)
  } else {
    nested_voronoi(.to_case_data(facilities), districts, min_dist = min_dist)
  }
  if (is.null(v) || nrow(v) == 0) return(NULL)
  v
}

# Tessellate all in-scope facilities together and clip to the union of the
# selected districts. Each cell keeps its own facility's admin. Uses the same
# correct cell->point assignment as create_voronoi (st_nearest_feature).
tessellate_to_selection <- function(facilities, districts, min_dist = 0) {
  if (nrow(facilities) == 0 || nrow(districts) == 0) return(NULL)
  boundary <- sf::st_union(sf::st_geometry(districts))

  cs_shp <- sf::st_as_sf(.to_case_data(facilities), coords = c("x", "y"),
                         crs = sf::st_crs(districts)) |>
    sf::st_filter(boundary) |>
    dplyr::filter(!is.na(catchment_pop))
  if (nrow(cs_shp) == 0) return(NULL)

  nearby <- sf::st_is_within_distance(cs_shp, cs_shp, dist = min_dist)
  cs_v <- cs_shp |>
    dplyr::mutate(jt = nearby) |>
    dplyr::nest_by(jt) |>
    dplyr::mutate(
      org_unit_uid   = list(data$org_unit_uid),
      year           = 2025L,
      catchment_pop  = sum(data$catchment_pop),
      total_cases    = sum(data$total_cases),
      cases_per_1000 = total_cases / catchment_pop * 1000,
      inc_zone       = factor(incidence_category(cases_per_1000), levels = zone_levels),
      geo_province   = data$geo_province[1],
      geo_district   = data$geo_district[1],
      geometry       = data$geometry[1]
    ) |>
    dplyr::ungroup() |>
    dplyr::select(-c(jt, data))

  if (nrow(cs_v) == 1) return(cs_v |> sf::st_set_geometry(boundary))

  pts   <- sf::st_geometry(sf::st_as_sf(cs_v))
  cells <- sf::st_collection_extract(sf::st_voronoi(sf::st_combine(pts)))
  cell_for_point <- sf::st_nearest_feature(pts, cells)
  v <- sf::st_intersection(cells[cell_for_point], boundary)

  dplyr::select(cs_v, -geometry) |>
    sf::st_set_geometry(v)
}

# Annotate each polygon with how its facilities were merged during tessellation
# (min_dist / exact-coordinate collapse). The org_unit_uid list-column records
# exactly which facilities fed each polygon; the retained anchor is the merged
# facility with the most cases (consistent with the exact-merge rule). For
# single-facility polygons n = 1 and merge_note is NA.
annotate_merges <- function(v_result, facilities) {
  cases_lookup <- stats::setNames(facilities$total_cases, facilities$org_unit_uid)
  uids <- v_result$org_unit_uid          # list-column

  n <- lengths(uids)
  retained <- vapply(uids, function(u) {
    if (length(u) <= 1) return(as.character(u[[1]]))
    cs <- cases_lookup[as.character(u)]
    cs[is.na(cs)] <- -Inf
    as.character(u[[which.max(cs)]])
  }, character(1))
  merged_str <- vapply(uids, function(u) paste(u, collapse = " | "), character(1))
  note <- ifelse(
    n > 1,
    paste0(n, " facilities merged in tessellation; total_cases and ",
           "catchment_pop summed; retained ID = ", retained, " (most cases)."),
    NA_character_
  )

  v_result$n_facilities_merged   <- n
  v_result$retained_org_unit_uid <- retained
  v_result$merged_org_unit_uids  <- merged_str
  v_result$merge_note            <- note
  v_result
}

# Per-HFCA summary table for display/CSV: drops geometry and renders the
# org_unit_uid list-column as a string.
hfca_summary_table <- function(v_result) {
  v_result |>
    sf::st_drop_geometry() |>
    dplyr::mutate(
      org_unit_uids = vapply(org_unit_uid, function(u) paste(u, collapse = " | "),
                             character(1))
    ) |>
    dplyr::select(
      org_unit_uids, geo_province, geo_district, year,
      catchment_pop, total_cases, cases_per_1000, inc_zone,
      dplyr::any_of(c("n_facilities_merged", "retained_org_unit_uid", "merge_note"))
    )
}
