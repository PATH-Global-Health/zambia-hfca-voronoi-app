# R/validate_upload.R
#
# Upload parsing, canonical column mapping (§3b), coordinate sanity, and the
# three-tier QA orchestrator (§3a). Shiny-free and namespaced; the Shiny module
# (R/mod_upload.R) drives these functions.
#
# Canonical internal schema (province/district are canonical; the legacy geo_
# prefix is demoted to a synonym):
CANONICAL_SCHEMA <- list(
  org_unit_uid  = list(required = TRUE,  type = "chr",
    synonyms = c("uid","org_unit","orgunit","id","facility_uid","hf_uid","dhis2_uid")),
  lon           = list(required = TRUE,  type = "num",
    synonyms = c("longitude","long","x","x_coord","lng","gps_lon")),
  lat           = list(required = TRUE,  type = "num",
    synonyms = c("latitude","y","y_coord","gps_lat")),
  total_cases   = list(required = TRUE,  type = "num",
    synonyms = c("cases","case_total","n_cases","malaria_cases","confirmed_cases")),
  catchment_pop = list(required = TRUE,  type = "num",
    synonyms = c("pop","population","catchment_population","cat_pop","pop_catchment")),
  name          = list(required = TRUE,  type = "chr",
    synonyms = c("facility","facility_name","hf_name","org_unit_name")),
  province      = list(required = FALSE, type = "chr",
    synonyms = c("geo_province","reported_province","prov")),
  district      = list(required = FALSE, type = "chr",
    synonyms = c("geo_district","reported_district","dist")),
  type          = list(required = FALSE, type = "chr",
    synonyms = c("facility_type","hf_type","level"))
)

canonical_fields  <- function() names(CANONICAL_SCHEMA)
required_fields   <- function() names(Filter(function(x) x$required, CANONICAL_SCHEMA))
numeric_fields    <- function() names(Filter(function(x) x$type == "num", CANONICAL_SCHEMA))

# Normalize a header: strip BOM, trim, lowercase, collapse non-alphanumerics to _.
normalize_header <- function(x) {
  x |>
    stringr::str_remove("^﻿") |>
    stringr::str_trim() |>
    stringr::str_to_lower() |>
    stringr::str_replace_all("[^a-z0-9]+", "_") |>
    stringr::str_replace_all("^_+|_+$", "")
}

# Auto-detect the mapping from uploaded headers to canonical fields (§3b).
# For each canonical field, match in order: exact canonical name, exact synonym,
# fuzzy (Jaro-Winkler >= fuzzy_threshold). A header already claimed at a higher
# confidence is not reused for a later field, avoiding auto-collisions.
# Returns a data.frame: canonical, required, matched_header (original, NA if none),
# confidence (exact/synonym/fuzzy/none).
detect_columns <- function(headers, fuzzy_threshold = 0.9) {
  norm <- normalize_header(headers)
  claimed <- rep(FALSE, length(headers))

  pick <- function(idx, conf, out) {
    out$matched_header <- headers[idx]
    out$confidence <- conf
    claimed[idx] <<- TRUE
    out
  }

  rows <- lapply(canonical_fields(), function(field) {
    spec <- CANONICAL_SCHEMA[[field]]
    out <- list(canonical = field, required = spec$required,
                matched_header = NA_character_, confidence = "none")

    # (a) exact canonical
    hit <- which(!claimed & norm == field)
    if (length(hit)) return(pick(hit[1], "exact", out))
    # (b) exact synonym
    hit <- which(!claimed & norm %in% spec$synonyms)
    if (length(hit)) return(pick(hit[1], "synonym", out))
    # (c) fuzzy against canonical + synonyms
    targets <- c(field, spec$synonyms)
    avail <- which(!claimed)
    if (length(avail)) {
      sims <- vapply(avail, function(i) {
        max(stringdist::stringsim(norm[i], targets, method = "jw"))
      }, numeric(1))
      best <- which.max(sims)
      if (length(best) && sims[best] >= fuzzy_threshold) {
        return(pick(avail[best], "fuzzy", out))
      }
    }
    out
  })

  do.call(rbind, lapply(rows, as.data.frame, stringsAsFactors = FALSE))
}

# Build a named mapping (canonical -> matched original header) from a
# detect_columns() result, dropping unmatched fields. Used to seed the mapping UI
# and as the default mapping for matched files.
auto_mapping <- function(detected) {
  m <- detected$matched_header
  names(m) <- detected$canonical
  m[!is.na(m)]
}

# Apply a confirmed mapping to the raw table (§3b validation rules + coercion).
# `mapping` is a named character vector canonical -> original header; unmapped
# optional fields are NA or "". Returns list(ok, data, errors). On failure `data`
# is NULL and `errors` lists the problems (for returning the user to the mapper).
apply_mapping <- function(raw, mapping) {
  errors <- character(0)
  mapping <- mapping[!is.na(mapping) & nzchar(mapping)]

  missing_req <- setdiff(required_fields(), names(mapping))
  if (length(missing_req)) {
    errors <- c(errors, paste0("Required field(s) not mapped: ",
                               paste(missing_req, collapse = ", ")))
  }
  dup_targets <- mapping[duplicated(mapping) | duplicated(mapping, fromLast = TRUE)]
  if (length(dup_targets)) {
    errors <- c(errors, paste0("A column is mapped to more than one field: ",
                               paste(sort(unique(dup_targets)), collapse = ", ")))
  }
  not_present <- setdiff(unname(mapping), names(raw))
  if (length(not_present)) {
    errors <- c(errors, paste0("Mapped column(s) not in file: ",
                               paste(not_present, collapse = ", ")))
  }
  if (length(errors)) return(list(ok = FALSE, data = NULL, errors = errors))

  out <- tibble::as_tibble(raw[, unname(mapping), drop = FALSE])
  names(out) <- names(mapping)

  # Type coercion + post-map numeric validation (§3b): numeric fields that fail
  # to coerce (non-blank original becomes NA) send the user back to the mapper.
  for (f in intersect(numeric_fields(), names(out))) {
    orig <- out[[f]]
    coerced <- suppressWarnings(as.numeric(as.character(orig)))
    new_na <- is.na(coerced) & !is.na(orig) & nzchar(trimws(as.character(orig)))
    if (any(new_na)) {
      errors <- c(errors, paste0("Field '", f, "' has ", sum(new_na),
                                 " non-numeric value(s) (e.g. '",
                                 as.character(orig[which(new_na)[1]]), "')."))
    }
    out[[f]] <- coerced
  }
  for (f in intersect(setdiff(canonical_fields(), numeric_fields()), names(out))) {
    out[[f]] <- as.character(out[[f]])
  }
  if (length(errors)) return(list(ok = FALSE, data = NULL, errors = errors))

  list(ok = TRUE, data = out, errors = character(0))
}

# Coordinate sanity (§3a.2 / §3b swap-nudge). Non-blocking signals for the UI.
# bbox is an sf::st_bbox (e.g. of the bundled districts); pass NULL to skip the
# out-of-bbox count.
check_coordinate_sanity <- function(tbl, bbox = NULL) {
  lon <- tbl$lon; lat <- tbl$lat
  res <- list(
    n_missing = sum(is.na(lon) | is.na(lat)),
    n_outside_bbox = NA_integer_,
    possible_lonlat_swap = FALSE
  )
  if (!is.null(bbox)) {
    inside <- !is.na(lon) & !is.na(lat) &
      lon >= bbox["xmin"] & lon <= bbox["xmax"] &
      lat >= bbox["ymin"] & lat <= bbox["ymax"]
    res$n_outside_bbox <- sum(!inside)
    # Swap heuristic: most lat values land in the bbox's lon range and vice versa.
    swapped_inside <- !is.na(lon) & !is.na(lat) &
      lat >= bbox["xmin"] & lat <= bbox["xmax"] &
      lon >= bbox["ymin"] & lon <= bbox["ymax"]
    res$possible_lonlat_swap <- sum(swapped_inside) > sum(inside)
  }
  res
}

# ── three-tier QA orchestrator (§3a) ──────────────────────────────────────────
# Input: a canonical, type-coerced table (from apply_mapping) and the bundled
# boundaries (list(districts, provinces)). Produces the cleaned facility table
# ready for tessellation plus all review tables and a summary.
#
# A mapped input may carry `.outside_action` values ("snap" or "exclude") from
# the review UI. They override the global snap setting for that row.
#
# opts: enable_snap (FALSE), snap_distance_m (2000), proximity_threshold_m (100),
#       proximity_review_thresholds_m (c(50,100,200,500)),
#       enable_exact_merge (FALSE).
run_upload_qa <- function(mapped_tbl, boundaries, opts = list()) {
  o <- utils::modifyList(list(
    enable_snap = FALSE, snap_distance_m = 2000,
    proximity_threshold_m = 100,
    proximity_review_thresholds_m = c(50, 100, 200, 500),
    enable_exact_merge = FALSE
  ), opts)

  districts <- boundaries$districts

  tbl <- tibble::as_tibble(mapped_tbl)
  tbl$.row_id <- seq_len(nrow(tbl))
  if (!".outside_action" %in% names(tbl)) tbl$.outside_action <- NA_character_
  tbl$.outside_action[!tbl$.outside_action %in% c("snap", "exclude")] <- NA_character_
  if (!"name" %in% names(tbl)) tbl$name <- NA_character_
  tbl$name <- dplyr::coalesce(tbl$name, tbl$org_unit_uid)

  # Tier: drop-by-default reasons. Negative (or missing) total_cases is rejected;
  # zero cases are valid and retained (they map to inc_zone "0").
  tbl$missing_coords <- is.na(tbl$lon) | is.na(tbl$lat)
  tbl$pop_invalid    <- is.na(tbl$catchment_pop) | tbl$catchment_pop <= 0
  tbl$cases_invalid  <- is.na(tbl$total_cases) | tbl$total_cases < 0

  # Geocode rows that have coordinates.
  geocoded <- geocode_facilities(
    tbl |> dplyr::filter(!missing_coords),
    districts
  )

  # Snap review for outside-boundary rows.
  snap_tbl <- snap_outside_admin_facilities(
    geocoded, districts, snap_distance_m = o$snap_distance_m
  )

  # Resolve snapping. A per-row choice overrides the global setting; an explicit
  # snap is already manually reviewed, so it is not limited by the auto-snap
  # distance. Otherwise the outside-boundary row stays "outside".
  geocoded <- geocoded |>
    dplyr::left_join(snap_tbl, by = ".row_id") |>
    dplyr::mutate(
      outside_boundaries_pre_snap = spatial_admin_missing,
      outside_action_override = .outside_action,
      snapped_inside_admin = spatial_admin_missing & (
        tidyr::replace_na(.outside_action == "snap", FALSE) |
          (is.na(.outside_action) & o$enable_snap &
             tidyr::replace_na(within_snap_distance, FALSE))
      ),
      outside_action = dplyr::case_when(
        !outside_boundaries_pre_snap ~ NA_character_,
        !is.na(.outside_action) ~ .outside_action,
        snapped_inside_admin ~ "snap",
        TRUE ~ "exclude"
      ),
      lon = dplyr::if_else(snapped_inside_admin, snapped_lon, lon),
      lat = dplyr::if_else(snapped_inside_admin, snapped_lat, lat),
      spatial_province = dplyr::if_else(snapped_inside_admin, nearest_province, spatial_province),
      spatial_district = dplyr::if_else(snapped_inside_admin, nearest_district, spatial_district),
      spatial_admin_missing = dplyr::if_else(snapped_inside_admin, FALSE, spatial_admin_missing),
      distance_moved_m = dplyr::if_else(snapped_inside_admin,
                                        distance_moved_m, NA_real_)
    )

  # Merge geocode results back onto the full table by .row_id.
  flags <- tbl |>
    dplyr::left_join(
      geocoded |>
        dplyr::select(.row_id, lon_g = lon, lat_g = lat,
                      reported_province, reported_district,
                      spatial_province, spatial_district, spatial_admin_missing,
                      outside_boundaries_pre_snap, outside_action_override,
                      outside_action,
                      province_mismatch, district_mismatch, any_admin_mismatch,
                      snapped_inside_admin, distance_moved_m,
                      distance_to_nearest_district_m, within_snap_distance),
      by = ".row_id"
    ) |>
    dplyr::mutate(
      # adopt snapped coordinates where applied
      lon = dplyr::coalesce(lon_g, lon),
      lat = dplyr::coalesce(lat_g, lat),
      spatial_admin_missing = tidyr::replace_na(spatial_admin_missing, FALSE),
      snapped_inside_admin  = tidyr::replace_na(snapped_inside_admin, FALSE),
      province_mismatch = tidyr::replace_na(province_mismatch, FALSE),
      district_mismatch = tidyr::replace_na(district_mismatch, FALSE),
      outside_not_snapped = !missing_coords & outside_boundaries_pre_snap & !snapped_inside_admin,
      dropped = missing_coords | pop_invalid | cases_invalid | outside_not_snapped,
      cleaning_decision = dplyr::case_when(
        missing_coords      ~ "Dropped: missing coordinates",
        pop_invalid         ~ "Dropped: catchment population missing or <= 0",
        cases_invalid       ~ "Dropped: total_cases missing or negative",
        outside_not_snapped ~ "Dropped: outside boundaries (not snapped)",
        snapped_inside_admin ~ "Retained after boundary snap",
        province_mismatch | district_mismatch ~ "Retained but flagged: admin mismatch",
        total_cases == 0    ~ "Retained: zero cases",
        TRUE                ~ "Retained: no flags"
      )
    ) |>
    dplyr::select(-lon_g, -lat_g)

  # Retained facilities, with output admin = spatial (decision 1) and the snap
  # audit columns carried through to outputs (§6).
  facilities <- flags |>
    dplyr::filter(!dropped) |>
    dplyr::mutate(
      province = spatial_province,
      district = spatial_district
    ) |>
    dplyr::select(org_unit_uid, name, dplyr::any_of("type"),
                  lon, lat, total_cases, catchment_pop,
                  province, district, reported_province, reported_district,
                  province_mismatch, district_mismatch,
                  snapped_inside_admin, distance_moved_m)

  # Exact-coordinate merge review (review-only by default; applied to the facility
  # table only when enable_exact_merge = TRUE — decision 2).
  exact <- merge_exact_coordinate_facilities(facilities)
  if (isTRUE(o$enable_exact_merge)) {
    facilities <- exact$facilities
  }

  # Proximity review (flag-only). build_proximity_review keys on .row_id, which the
  # facilities table doesn't carry, so add a transient one for this call.
  proximity <- build_proximity_review(
    dplyr::mutate(facilities, .row_id = dplyr::row_number()),
    threshold_m = o$proximity_threshold_m,
    review_thresholds_m = o$proximity_review_thresholds_m
  )

  # Per-facility cleaning review over ALL uploaded rows.
  exact_dupe_rows <- exact$merge_lookup |>
    dplyr::distinct(org_unit_uid, merge_group_id, merge_role, merge_note)
  cleaning_review <- flags |>
    dplyr::left_join(exact_dupe_rows, by = "org_unit_uid") |>
    dplyr::mutate(
      exact_coordinate_duplicate = !is.na(merge_group_id),
      retained_for_mapping = !dropped
    ) |>
    dplyr::select(
      .row_id, org_unit_uid, name, type = dplyr::any_of("type"),
      reported_province, reported_district, spatial_province, spatial_district,
      lon, lat, total_cases, catchment_pop,
      missing_coords, pop_invalid, spatial_admin_missing,
      outside_boundaries_pre_snap, outside_action_override, outside_action,
      within_snap_distance, distance_to_nearest_district_m,
      snapped_inside_admin, distance_moved_m,
      province_mismatch, district_mismatch,
      exact_coordinate_duplicate, merge_group_id, merge_role, merge_note,
      retained_for_mapping, cleaning_decision
    ) |>
    dplyr::arrange(cleaning_decision, reported_province, reported_district, name)

  # Drop counts come from the (mutually exclusive) cleaning_decision so reasons
  # never double-count.
  ndec <- function(label) sum(flags$cleaning_decision == label)
  summary <- tibble::tibble(
    metric = c(
      "total_uploaded", "dropped_missing_coordinates",
      "dropped_pop_invalid", "dropped_cases_invalid",
      "outside_boundaries_pre_snap", "snapped_inside_admin",
      "dropped_outside_not_snapped", "admin_mismatch_flagged",
      "exact_coordinate_duplicate_rows", "retained_for_mapping",
      "cases_uploaded", "cases_retained"
    ),
    n = c(
      nrow(flags),
      ndec("Dropped: missing coordinates"),
      ndec("Dropped: catchment population missing or <= 0"),
      ndec("Dropped: total_cases missing or negative"),
      sum(flags$outside_boundaries_pre_snap, na.rm = TRUE),
      sum(flags$snapped_inside_admin),
      ndec("Dropped: outside boundaries (not snapped)"),
      sum(flags$province_mismatch | flags$district_mismatch),
      sum(cleaning_review$exact_coordinate_duplicate),
      sum(!flags$dropped),
      sum(flags$total_cases, na.rm = TRUE),
      sum(flags$total_cases[!flags$dropped], na.rm = TRUE)
    )
  )

  list(
    facilities = facilities,
    cleaning_review = cleaning_review,
    proximity = proximity,
    exact_merge = exact$merge_lookup,
    summary = summary,
    opts = o
  )
}
