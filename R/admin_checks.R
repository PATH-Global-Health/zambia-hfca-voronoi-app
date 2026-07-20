# R/admin_checks.R
#
# Spatial / admin QA helpers for the upload pipeline, lifted and adapted from
#   02_data-preparation/hfca-incidence/00_scripts/00_data-prep.R
# to the app's canonical column names (province/district, name, org_unit_uid,
# lon/lat, total_cases, catchment_pop) and a stable internal row key (.row_id).
#
# Shiny-free and namespaced so it can be source()d by app.R and unit-tested.
# Two adaptations vs the batch:
#   * a single st_join against the bundled district layer yields BOTH
#     spatial_province and spatial_district (the district layer carries both);
#   * snapping takes a snap_distance_m parameter (default 2 km) and records a
#     true distance_moved_m = distance(original, snapped).

# ── name normalisation (verbatim from 00_data-prep.R) ─────────────────────────
# Standardize admin names before comparing reported and spatial values, so case
# or extra whitespace does not produce false mismatch flags.
normalize_admin_name <- function(x) {
  x |>
    stringr::str_to_lower() |>
    stringr::str_squish()
}

# ── connected components (verbatim from 00_data-prep.R) ───────────────────────
# Group facilities into connected clusters from a neighbour list so multi-facility
# proximity clusters are reviewed, not just isolated pairs.
find_connected_components <- function(neighbor_list) {
  component_id <- integer(length(neighbor_list))
  current_component <- 0L

  for (i in seq_along(neighbor_list)) {
    if (component_id[[i]] != 0L) next
    current_component <- current_component + 1L
    queue <- i
    component_id[[i]] <- current_component
    while (length(queue) > 0) {
      node <- queue[[1]]
      queue <- queue[-1]
      for (neighbor in neighbor_list[[node]]) {
        if (component_id[[neighbor]] == 0L) {
          component_id[[neighbor]] <- current_component
          queue <- c(queue, neighbor)
        }
      }
    }
  }
  component_id
}

# ── spatial geocode + admin mismatch ──────────────────────────────────────────
# Spatially join facilities (must have non-missing numeric lon/lat and a .row_id)
# to the district layer to recover province/district, and flag where the reported
# admin disagrees with the mapped location. Mismatch is a review flag, never a
# removal. `district_shp` must carry `province` and `district`.
#
# Returns the input tibble (geometry dropped) plus:
#   reported_province, reported_district  (copies of uploaded province/district,
#                                          NA if not supplied)
#   spatial_province, spatial_district    (from the containing district)
#   spatial_admin_missing                 (TRUE = outside all districts)
#   province_mismatch, district_mismatch, any_admin_mismatch
geocode_facilities <- function(facility_tbl, district_shp) {
  stopifnot(".row_id" %in% names(facility_tbl),
            all(c("lon", "lat") %in% names(facility_tbl)))

  reported_province <- if ("province" %in% names(facility_tbl)) {
    as.character(facility_tbl$province)
  } else NA_character_
  reported_district <- if ("district" %in% names(facility_tbl)) {
    as.character(facility_tbl$district)
  } else NA_character_

  facility_sf <- facility_tbl |>
    dplyr::mutate(reported_province = reported_province,
                  reported_district = reported_district) |>
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) |>
    sf::st_join(
      district_shp |>
        dplyr::transmute(spatial_province = province,
                         spatial_district = district),
      left = TRUE
    )

  facility_sf |>
    sf::st_drop_geometry() |>
    # A point on a shared boundary can match two districts; keep the first so
    # .row_id stays unique for downstream joins.
    dplyr::distinct(.row_id, .keep_all = TRUE) |>
    dplyr::mutate(
      spatial_admin_missing = is.na(spatial_province) | is.na(spatial_district),
      province_mismatch = dplyr::if_else(
        spatial_admin_missing | is.na(reported_province), FALSE,
        normalize_admin_name(reported_province) != normalize_admin_name(spatial_province)
      ),
      district_mismatch = dplyr::if_else(
        spatial_admin_missing | is.na(reported_district), FALSE,
        normalize_admin_name(reported_district) != normalize_admin_name(spatial_district)
      ),
      any_admin_mismatch = province_mismatch | district_mismatch
    )
}

# ── snap outside-boundary facilities to the nearest district ──────────────────
# For rows flagged spatial_admin_missing, move the point just inside the nearest
# district (inward_snap_m past the boundary). Reports distance to that district,
# whether it is within snap_distance_m, the snapped coordinates, and the true
# distance moved. Does NOT decide keep-vs-drop or set snapped_inside_admin — the
# orchestrator gates that on the user's opt-in snap choice and snap distance.
#
# Returns a tibble keyed by .row_id (empty, with the right columns, if nothing is
# outside).
snap_outside_admin_facilities <- function(facility_tbl, district_shp,
                                          snap_distance_m = 2000,
                                          inward_snap_m = 10) {
  empty <- tibble::tibble(
    .row_id = integer(), nearest_province = character(),
    nearest_district = character(), distance_to_nearest_district_m = numeric(),
    within_snap_distance = logical(), snapped_lon = numeric(),
    snapped_lat = numeric(), distance_moved_m = numeric()
  )

  outside_rows <- dplyr::filter(facility_tbl, spatial_admin_missing)
  if (nrow(outside_rows) == 0) return(empty)   # avoid st_as_sf bbox on 0 rows
  outside_tbl <- sf::st_as_sf(outside_rows, coords = c("lon", "lat"),
                              crs = 4326, remove = FALSE)

  # Work on geometry only (avoids "attributes constant over geometries" warnings).
  outside_geom  <- sf::st_geometry(sf::st_transform(outside_tbl, 3857))
  district_geom_3857 <- sf::st_geometry(sf::st_transform(district_shp, 3857))
  dmat <- sf::st_distance(outside_geom, district_geom_3857)
  nearest_idx    <- apply(dmat, 1, which.min)
  nearest_dist_m <- as.numeric(apply(dmat, 1, min))   # 3857 units are metres

  snapped_3857 <- purrr::map2(
    seq_along(outside_geom), nearest_idx,
    function(i, idx) {
      point_geom    <- outside_geom[i]
      district_geom <- district_geom_3857[idx]
      nearest_line  <- sf::st_nearest_points(point_geom, district_geom)
      nearest_pts   <- sf::st_cast(nearest_line, "POINT")
      boundary_point  <- nearest_pts[2]
      interior_point  <- sf::st_point_on_surface(district_geom)
      inward_line     <- sf::st_nearest_points(boundary_point, interior_point)
      inward_length_m <- as.numeric(sf::st_length(inward_line))

      if (is.na(inward_length_m) || inward_length_m == 0) {
        return(sf::st_geometry(boundary_point)[[1]])
      }
      inward_fraction <- min(inward_snap_m / inward_length_m, 0.5)
      inward_sample   <- sf::st_line_sample(inward_line, sample = inward_fraction)
      if (length(inward_sample[[1]]) == 0) {
        sf::st_geometry(boundary_point)[[1]]
      } else {
        sf::st_cast(inward_sample, "POINT")[[1]]
      }
    }
  )
  snapped_3857 <- sf::st_sfc(snapped_3857, crs = 3857)
  snapped_4326 <- sf::st_transform(snapped_3857, 4326)
  snapped_coords <- sf::st_coordinates(snapped_4326)

  distance_moved_m <- as.numeric(sf::st_distance(
    sf::st_geometry(outside_tbl), snapped_4326, by_element = TRUE
  ))

  tibble::tibble(
    .row_id = outside_tbl$.row_id,
    nearest_province = district_shp$province[nearest_idx],
    nearest_district = district_shp$district[nearest_idx],
    distance_to_nearest_district_m = round(nearest_dist_m, 1),
    within_snap_distance = nearest_dist_m <= snap_distance_m,
    snapped_lon = snapped_coords[, "X"],
    snapped_lat = snapped_coords[, "Y"],
    distance_moved_m = round(distance_moved_m, 1)
  )
}

# ── merge facilities at identical coordinates ─────────────────────────────────
# Collapse rows that share the exact same lon/lat. The retained record is the one
# with the most cases (tie-break by name then org_unit_uid); total_cases and
# catchment_pop are SUMMED across the co-located rows. Returns the merged facility
# table and an auditable lookup carrying the unified merge-flag schema.
merge_exact_coordinate_facilities <- function(facility_tbl) {
  grouped <- facility_tbl |>
    dplyr::group_by(lon, lat) |>
    dplyr::arrange(dplyr::desc(total_cases), name, org_unit_uid, .by_group = TRUE) |>
    dplyr::mutate(
      merge_group_id      = dplyr::cur_group_id(),
      n_facilities_merged = dplyr::n(),
      is_retained         = dplyr::row_number() == 1,
      exact_coordinate_merged = n_facilities_merged > 1,
      merged_total_cases  = sum(total_cases, na.rm = TRUE),
      merged_total_pop    = sum(catchment_pop, na.rm = TRUE),
      retained_org_unit_uid = dplyr::first(org_unit_uid),
      merged_org_unit_uids  = paste(org_unit_uid, collapse = " | ")
    ) |>
    dplyr::ungroup()

  merge_lookup <- grouped |>
    dplyr::filter(exact_coordinate_merged) |>
    dplyr::transmute(
      merge_group_id,
      lon, lat,
      n_facilities_merged,
      retained_org_unit_uid,
      merged_org_unit_uids,
      org_unit_uid,
      name,
      total_cases,
      catchment_pop,
      total_cases_merged = merged_total_cases,
      catchment_pop_merged = merged_total_pop,
      merge_role = dplyr::if_else(is_retained, "retained", "merged_away"),
      merge_note = paste0(
        n_facilities_merged, " facilities merged at identical coordinates; ",
        "total_cases and catchment_pop summed; retained ID = ",
        retained_org_unit_uid, " (most cases)."
      )
    ) |>
    dplyr::arrange(merge_group_id, dplyr::desc(merge_role == "retained"),
                   dplyr::desc(total_cases))

  merged_facilities <- grouped |>
    dplyr::filter(is_retained) |>
    dplyr::mutate(
      total_cases_pre_merge   = total_cases,
      catchment_pop_pre_merge = catchment_pop,
      total_cases   = merged_total_cases,
      catchment_pop = merged_total_pop
    ) |>
    dplyr::select(-merged_total_cases, -merged_total_pop, -is_retained)

  list(facilities = merged_facilities, merge_lookup = merge_lookup)
}

# ── proximity review (adapted from 00_data-prep.R) ────────────────────────────
# Flag-only review of facilities within threshold_m of each other, plus a small
# scan over review_thresholds_m to justify the cutoff. Never alters data. Uses
# canonical columns (name, province, district, total_cases). Keyed by .row_id.
build_proximity_review <- function(facility_tbl,
                                   threshold_m = 100,
                                   review_thresholds_m = c(50, 100, 200, 500)) {
  facility_sf <- facility_tbl |>
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE)

  threshold_summary <- purrr::map_dfr(review_thresholds_m, function(tv) {
    nb <- sf::st_is_within_distance(facility_sf, facility_sf,
                                    dist = units::set_units(tv, "m"))
    edges <- tibble::tibble(from = rep(seq_along(nb), lengths(nb)),
                            to = unlist(nb)) |>
      dplyr::filter(from < to)
    tibble::tibble(
      threshold_m = tv,
      close_pairs = nrow(edges),
      facilities_involved = dplyr::n_distinct(c(edges$from, edges$to))
    )
  })

  nb <- sf::st_is_within_distance(facility_sf, facility_sf,
                                  dist = units::set_units(threshold_m, "m"))
  nb <- purrr::map2(nb, seq_along(nb), ~ setdiff(.x, .y))
  edges <- tibble::tibble(from = rep(seq_along(nb), lengths(nb)),
                          to = unlist(nb)) |>
    dplyr::filter(from < to)

  if (nrow(edges) == 0) {
    return(list(
      threshold_summary = threshold_summary,
      pairs = tibble::tibble(),
      groups = tibble::tibble(),
      facilities = facility_tbl[0, ] |>
        dplyr::mutate(proximity_group_id = integer())
    ))
  }

  component_id <- find_connected_components(nb)
  group_sizes <- tibble::tibble(proximity_group_id = component_id) |>
    dplyr::count(proximity_group_id, name = "n_facilities") |>
    dplyr::filter(n_facilities > 1)

  distance_m <- as.numeric(units::set_units(
    sf::st_distance(facility_sf[edges$from, ], facility_sf[edges$to, ],
                    by_element = TRUE), "m"))

  ft <- facility_tbl
  pairs <- edges |>
    dplyr::mutate(distance_m = round(distance_m, 1)) |>
    dplyr::transmute(
      proximity_group_id = component_id[from],
      row_id_1 = ft$.row_id[from], org_unit_uid_1 = ft$org_unit_uid[from],
      name_1 = ft$name[from], total_cases_1 = ft$total_cases[from],
      row_id_2 = ft$.row_id[to], org_unit_uid_2 = ft$org_unit_uid[to],
      name_2 = ft$name[to], total_cases_2 = ft$total_cases[to],
      distance_m
    ) |>
    dplyr::arrange(distance_m, proximity_group_id)

  facilities <- ft |>
    dplyr::mutate(proximity_group_id = component_id) |>
    dplyr::semi_join(group_sizes, by = "proximity_group_id") |>
    dplyr::arrange(proximity_group_id, name)

  groups <- facilities |>
    dplyr::group_by(proximity_group_id) |>
    dplyr::summarise(
      n_facilities = dplyr::n(),
      total_cases_group = sum(total_cases, na.rm = TRUE),
      names = paste(name, collapse = " | "),
      org_unit_uids = paste(org_unit_uid, collapse = " | "),
      .groups = "drop"
    ) |>
    dplyr::left_join(
      pairs |>
        dplyr::group_by(proximity_group_id) |>
        dplyr::summarise(min_pair_distance_m = min(distance_m),
                         max_pair_distance_m = max(distance_m),
                         n_close_pairs = dplyr::n(), .groups = "drop"),
      by = "proximity_group_id"
    ) |>
    dplyr::arrange(min_pair_distance_m, dplyr::desc(n_facilities))

  list(threshold_summary = threshold_summary, pairs = pairs,
       groups = groups, facilities = facilities)
}
